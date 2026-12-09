// store.rs — the message log and the people.
//
// The engine keeps no messages, so the app keeps its own: one append-only file
// per circle, a sealed record to a line (vault.rs), in the Mac app's format
// (Sources/Store.swift). Reactions are records in the same file, folded onto
// their message when the log loads.

use serde::{Deserialize, Serialize};
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::io::Write;
use std::os::unix::fs::OpenOptionsExt;
use std::path::PathBuf;

use crate::{paths, vault};

#[derive(Serialize, Deserialize, Clone, Debug, Default)]
pub struct Preview {
    pub url: String,
    #[serde(default)]
    pub title: String,
    #[serde(default)]
    pub description: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub image: Option<String>, // the preview picture on disk
}

#[derive(Serialize, Deserialize, Clone, Debug, Default)]
#[serde(rename_all = "camelCase")]
pub struct Msg {
    pub ts: i64,        // sent timestamp, unix ms: Signal's message id
    pub author: String, // sender ACI
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    #[serde(default)]
    pub body: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub files: Option<Vec<String>>, // attachment paths on disk
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub file_names: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub previews: Option<Vec<Preview>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub quote: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub kind: Option<String>, // None = a message, "reaction"; "pending" only in memory
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub target: Option<i64>, // a reaction: the message it lands on
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub emoji: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub remove: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub expires: Option<i64>, // unix ms when a disappearing message goes
}

pub fn now_ms() -> i64 {
    std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_millis() as i64).unwrap_or(0)
}

pub struct CircleLog {
    pub gid: String,
    pub msgs: Vec<Msg>,
    pub reactions: HashMap<i64, BTreeMap<String, BTreeSet<String>>>, // ts → emoji → authors
    seen: HashSet<String>,
    records: Vec<Msg>,   // every record of the file, to write it again
    closed: Vec<String>, // lines this key does not open: kept as they are
    file: Option<PathBuf>, // None: kept in memory only
}

impl CircleLog {
    pub fn file_for(gid: &str) -> PathBuf {
        let h = Sha256::digest(gid.as_bytes());
        paths::log_dir().join(format!("{}.jsonl", hex::encode(&h[..8])))
    }

    pub fn memory(gid: &str) -> CircleLog {
        CircleLog { gid: gid.into(), msgs: vec![], reactions: HashMap::new(), seen: HashSet::new(), records: vec![], closed: vec![], file: None }
    }

    pub fn open(gid: &str) -> CircleLog {
        let mut log = CircleLog::memory(gid);
        let file = Self::file_for(gid);
        let text = std::fs::read_to_string(&file).unwrap_or_default();
        let mut plain = false; // a log from before the seal
        for line in text.lines().filter(|l| !l.is_empty()) {
            let data = if line.starts_with('{') {
                plain = true;
                Some(line.as_bytes().to_vec())
            } else {
                vault::open(line, gid)
            };
            match data.and_then(|d| serde_json::from_slice::<Msg>(&d).ok()) {
                Some(m) => {
                    if log.fold(&m) {
                        log.records.push(m);
                    }
                }
                None => {
                    if !line.starts_with('{') {
                        log.closed.push(line.to_string());
                    }
                }
            }
        }
        log.msgs.sort_by_key(|m| m.ts);
        log.file = Some(file);
        if !log.prune(now_ms()) && plain {
            log.rewrite();
        }
        log
    }

    // false when the record was already in the log.
    pub fn add(&mut self, m: Msg) -> bool {
        if !self.fold(&m) {
            return false;
        }
        self.records.push(m.clone());
        let n = self.msgs.len();
        if n > 1 && self.msgs[n - 1].ts < self.msgs[n - 2].ts {
            self.msgs.sort_by_key(|m| m.ts);
        }
        if let (Some(file), Ok(json)) = (&self.file, serde_json::to_vec(&m)) {
            if let Some(line) = vault::seal(&json, &self.gid) {
                let f = std::fs::OpenOptions::new().append(true).create(true).mode(0o600).open(file);
                if let Ok(mut f) = f {
                    let _ = f.write_all(format!("{line}\n").as_bytes());
                }
            }
        }
        true
    }

    // A message its sender deleted for everyone. true when it was here.
    pub fn remove(&mut self, ts: i64, author: &str) -> bool {
        let author = author.to_string();
        self.drop_where(move |m| m.ts == ts && m.author == author)
    }

    // Disappearing messages that are past their time go. true when any went.
    pub fn prune(&mut self, now: i64) -> bool {
        self.drop_where(move |m| m.expires.unwrap_or(i64::MAX) <= now)
    }

    fn drop_where(&mut self, gone: impl Fn(&Msg) -> bool) -> bool {
        let out: Vec<Msg> = self.msgs.iter().filter(|m| gone(m)).cloned().collect();
        if out.is_empty() {
            return false;
        }
        let times: HashSet<i64> = out.iter().map(|m| m.ts).collect();
        self.msgs.retain(|m| !gone(m));
        self.records.retain(|m| if m.kind.as_deref() == Some("reaction") { !times.contains(&m.target.unwrap_or(0)) } else { !gone(m) });
        for t in &times {
            self.reactions.remove(t);
        }
        // Only files the app itself was given: a path from anywhere else is left alone.
        let own = [paths::attachments_dir(), paths::root().join("media")];
        for m in &out {
            let files = m.files.clone().unwrap_or_default().into_iter().chain(m.previews.iter().flatten().filter_map(|p| p.image.clone()));
            for path in files {
                if own.iter().any(|dir| path.starts_with(&format!("{}/", dir.display()))) {
                    let _ = std::fs::remove_file(&path);
                }
            }
        }
        self.rewrite();
        true
    }

    // The whole file again, every line sealed. Without the key the file stays as it is.
    fn rewrite(&self) {
        let Some(file) = &self.file else { return };
        if vault::log_key().is_none() {
            return;
        }
        let mut lines = self.closed.clone();
        for m in &self.records {
            match serde_json::to_vec(m).ok().and_then(|j| vault::seal(&j, &self.gid)) {
                Some(line) => lines.push(line),
                None => return,
            }
        }
        let mut text = lines.join("\n");
        if !lines.is_empty() {
            text.push('\n');
        }
        let _ = paths::write_private(file, text.as_bytes());
    }

    fn fold(&mut self, m: &Msg) -> bool {
        if m.kind.as_deref() == Some("reaction") {
            let (Some(t), Some(e)) = (m.target, m.emoji.clone()) else { return false };
            let key = format!("r{t}|{}|{e}|{}|{}", m.author, m.remove == Some(true), m.ts);
            if !self.seen.insert(key) {
                return false;
            }
            if m.remove == Some(true) {
                if let Some(set) = self.reactions.get_mut(&t).and_then(|by| by.get_mut(&e)) {
                    set.remove(&m.author);
                }
            } else {
                self.reactions.entry(t).or_default().entry(e).or_default().insert(m.author.clone());
            }
            return true;
        }
        if !self.seen.insert(format!("{}|{}", m.ts, m.author)) {
            return false;
        }
        self.msgs.push(m.clone());
        true
    }

    pub fn unread(&self, since: i64, me: &str) -> usize {
        self.msgs.iter().rev().take_while(|m| m.ts > since).filter(|m| m.author != me).count()
    }
}

// ─── people ──────────────────────────────────────────────────────────────────

#[derive(Clone, Debug, Default)]
pub struct Person {
    pub name: String,
    pub color: Option<String>, // hex
    pub roles: Vec<String>,    // "Infra Circle: Secretary"
}

#[derive(Default)]
pub struct People {
    by_aci: HashMap<String, Person>,
    contacts: HashMap<String, String>,
}

impl People {
    // The optional people ledger (people.json), as the Mac app reads it.
    pub fn load(ledger: Option<&str>) -> People {
        let mut people = People::default();
        let Some(path) = ledger else { return people };
        let Some(j) = std::fs::read(paths::expand(path)).ok().and_then(|d| serde_json::from_slice::<Value>(&d).ok()) else {
            return people;
        };
        if let Some(all) = j.get("people").and_then(Value::as_object) {
            for e in all.values() {
                let Some(aci) = e.pointer("/signal/aci").and_then(Value::as_str) else { continue };
                let person = Person {
                    name: e.get("name").and_then(Value::as_str).unwrap_or("?").to_string(),
                    color: e.pointer("/wiki/color").and_then(Value::as_str).map(str::to_string),
                    roles: e.get("roles").and_then(Value::as_array).map(|r| r.iter().filter_map(Value::as_str).map(str::to_string).collect()).unwrap_or_default(),
                };
                people.by_aci.insert(aci.to_lowercase(), person);
            }
        }
        people
    }

    // The engine's contacts: [{uuid, name}].
    pub fn set_contacts(&mut self, list: &[Value]) {
        for c in list {
            let (Some(u), Some(n)) = (c.get("uuid").and_then(Value::as_str), c.get("name").and_then(Value::as_str)) else { continue };
            if !n.trim().is_empty() {
                self.contacts.insert(u.to_lowercase(), n.trim().to_string());
            }
        }
    }

    pub fn set(&mut self, aci: &str, name: &str) {
        self.contacts.insert(aci.to_lowercase(), name.to_string());
    }

    pub fn person(&self, aci: &str, fallback: Option<&str>) -> Person {
        if let Some(p) = self.by_aci.get(&aci.to_lowercase()) {
            return p.clone();
        }
        let name = self.contacts.get(&aci.to_lowercase()).map(String::as_str).or(fallback).filter(|n| !n.is_empty()).unwrap_or("someone");
        Person { name: name.to_string(), color: None, roles: vec![] }
    }

    pub fn name(&self, aci: &str, fallback: Option<&str>) -> String {
        self.person(aci, fallback).name
    }

    // Role holders for one circle: [(role, name)] from "<key> Circle: <role>".
    pub fn roles(&self, key: &str) -> Vec<(String, String)> {
        let mut out = vec![];
        for p in self.by_aci.values() {
            for r in &p.roles {
                if let Some((circle, role)) = r.split_once(':') {
                    if circle.trim().to_lowercase().starts_with(&key.to_lowercase()) {
                        out.push((role.trim().to_string(), p.name.clone()));
                    }
                }
            }
        }
        out.sort();
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reactions_fold_onto_their_message() {
        let mut log = CircleLog::memory("g");
        assert!(log.add(Msg { ts: 10, author: "a".into(), body: "hi".into(), ..Default::default() }));
        assert!(!log.add(Msg { ts: 10, author: "a".into(), body: "hi".into(), ..Default::default() }));
        log.add(Msg { ts: 11, author: "b".into(), kind: Some("reaction".into()), target: Some(10), emoji: Some("👍".into()), ..Default::default() });
        assert_eq!(log.reactions[&10]["👍"].len(), 1);
        log.add(Msg { ts: 12, author: "b".into(), kind: Some("reaction".into()), target: Some(10), emoji: Some("👍".into()), remove: Some(true), ..Default::default() });
        assert!(log.reactions[&10]["👍"].is_empty());
        assert_eq!(log.msgs.len(), 1);
        assert_eq!(log.unread(0, "b"), 1);
        assert_eq!(log.unread(10, "b"), 0);
    }

    #[test]
    fn disappearing_messages_go() {
        let mut log = CircleLog::memory("g");
        log.add(Msg { ts: 1, author: "a".into(), body: "stays".into(), ..Default::default() });
        log.add(Msg { ts: 2, author: "a".into(), body: "goes".into(), expires: Some(100), ..Default::default() });
        assert!(log.prune(101));
        assert_eq!(log.msgs.len(), 1);
        assert_eq!(log.msgs[0].body, "stays");
    }

    // The Mac app's records read here, and ours there: the same field names.
    #[test]
    fn the_record_is_the_mac_apps() {
        let m: Msg = serde_json::from_str(r#"{"ts":5,"author":"u","body":"x","fileNames":["a.png"],"files":["/p"]}"#).unwrap();
        assert_eq!(m.file_names.as_deref(), Some(&["a.png".to_string()][..]));
        let back = serde_json::to_string(&m).unwrap();
        assert!(back.contains("\"fileNames\""));
        assert!(!back.contains("\"quote\""));
    }
}
