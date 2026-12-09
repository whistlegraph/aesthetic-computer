// app.rs — the controller: all state, and every decision about what shows.
//
// The Mac app's App.swift, for Linux. ui.rs builds the window and draws each
// place; this file holds the circles, the two logins and the Signal engine.
//
// How a change moves (as in SCHEMA.md):
//   a message arrives  engine line → said → handle → ingest → CircleLog::add → refresh
//   something picked   a tab, a token, a search hit → go(place) → refresh
//   a message is sent  composer → send: into `pending`, to the engine, then into the log
// `refresh()` (ui.rs) is the one place the sheet is decided.

use adw::prelude::*;
use webkit::prelude::*;
use gtk::{gio, glib};
use serde_json::{json, Value};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::time::{Duration, Instant};

use crate::aclogin;
use crate::engine::Engine;
use crate::paths::{self, CircleConf, Config, State};
use crate::store::{now_ms, CircleLog, Msg, People};
use crate::theme::Colors;
use crate::updater::{self, Update};
use crate::vault;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Place {
    Home,
    Circle(usize),
    Wiki,
    Code,
    Search,
    Login,
}

impl Place {
    pub fn key(&self) -> String {
        match self {
            Place::Home => "home".into(),
            Place::Circle(i) => format!("c{i}"),
            Place::Wiki => "wiki".into(),
            Place::Code => "code".into(),
            Place::Search => "search".into(),
            Place::Login => "login".into(),
        }
    }
}

pub struct Circle {
    pub conf: CircleConf,
    pub log: CircleLog,
    pub members: Vec<String>, // their Signal ids, for the "@" list
    pub can_send: bool,
}

#[derive(Clone, Debug)]
pub struct Account {
    pub uuid: String,
    #[allow(dead_code)] // kept beside the store, as the Mac app keeps it
    pub number: String,
}

pub struct Row {
    pub place: Place,
    pub button: gtk::Button,
    pub badge: gtk::Label,
}

pub struct App {
    pub gapp: adw::Application,
    pub win: adw::ApplicationWindow,
    pub title: adw::WindowTitle,
    pub browser_btn: gtk::Button,
    pub logo: gtk::DrawingArea,
    pub rail_rows: gtk::Box,
    pub foot: gtk::Box,
    pub rows: RefCell<Vec<Row>>,
    pub stack: gtk::Stack,
    // home: the donut
    pub donut: gtk::DrawingArea,
    pub tokens: gtk::Fixed,
    pub home_status: gtk::Label,
    // a circle
    pub chat_title: gtk::Label,
    pub chat_sub: gtk::Label,
    pub ledger: gtk::ListBox,
    pub ledger_scroll: gtk::ScrolledWindow,
    pub status: gtk::Label,
    pub composer: gtk::Entry,
    pub send_btn: gtk::Button,
    pub mention_pop: gtk::Revealer,
    pub mention_list: gtk::ListBox,
    pub mention_hits: RefCell<Vec<(String, String)>>,
    pub shown_chat: Cell<Option<usize>>,
    pub textures: RefCell<HashMap<String, Option<gtk::gdk::Texture>>>,
    // the wiki and the code
    pub wiki: webkit::WebView,
    pub code: webkit::WebView,
    pub wiki_loaded: Cell<bool>,
    pub code_loaded: Cell<bool>,
    // search
    pub search_entry: gtk::SearchEntry,
    pub found: gtk::ListBox,
    pub found_targets: RefCell<Vec<Place>>,
    // the logins
    pub signal_small: gtk::Label,
    pub gate_btn: gtk::Button,
    pub signing_in: RefCell<Option<Arc<AtomicBool>>>, // set to stop a sign-in that waits on the browser
    pub club_cookies: RefCell<Vec<webkit::soup::Cookie>>, // the club login a gate gave this window
    pub link_panel: gtk::Box,
    pub qr: gtk::Picture,
    pub link_status: gtk::Label,
    // the look
    pub css: gtk::CssProvider,
    pub colors: Cell<Colors>,
    // state
    pub conf: RefCell<Config>,
    pub state: RefCell<State>,
    pub circles: RefCell<Vec<Circle>>,
    pub people: RefCell<People>,
    pub account: RefCell<Option<Account>>,
    pub place: Cell<Place>,
    pub wash: RefCell<String>,
    pub pending: RefCell<HashMap<String, Vec<Msg>>>, // by group: sent, not yet landed
    pub engine: Engine,
    pub engine_key: RefCell<Option<String>>,
    pub linking: Cell<bool>,
    pub chosen: RefCell<Vec<(String, String)>>, // mentions picked in the composer: (name, uuid)
    pub update: RefCell<Option<Update>>,
    pub demo: bool,
    pub t0: Instant,
    pub relaunch: Cell<bool>,
    pub group_tries: Cell<u32>,
}

impl App {
    // ─── starting ────────────────────────────────────────────────────────────

    pub fn start(self: &Rc<Self>) {
        self.actions();
        self.apply_css();
        self.build_rail();
        self.go(Place::Home);
        self.win.present();
        self.tick();
        if self.demo {
            crate::demo::load(self);
        } else {
            self.open_keys();
            self.check_update_later(Duration::from_secs(4));
        }
        if let Ok(path) = std::env::var("NCC_SNAPSHOT") {
            let wait = std::env::var("NCC_SNAPSHOT_DELAY").ok().and_then(|s| s.parse().ok()).unwrap_or(4.0);
            let app = self.clone();
            glib::timeout_add_local_once(Duration::from_secs_f64(wait), move || app.snapshot(&path));
        }
    }

    // The keyring is asked on a thread of its own: it may show a prompt.
    fn open_keys(self: &Rc<Self>) {
        self.set_status("opening the keyring…");
        let (tx, rx) = async_channel::bounded(1);
        std::thread::spawn(move || {
            let log = vault::keyring_key(vault::LOG_SERVICE, "NCCd chat log key", "NCC_LOG_KEY");
            let eng = vault::keyring_key(vault::ENGINE_SERVICE, "NCCd Signal store key", "NCC_ENGINE_KEY");
            let _ = tx.send_blocking((log, eng));
        });
        let app = self.clone();
        glib::spawn_future_local(async move {
            let Ok((log, eng)) = rx.recv().await else { return };
            app.set_status("");
            match log {
                Ok(k) => vault::set_log_key(Some(k)),
                Err(e) => {
                    vault::set_log_key(None);
                    app.set_status(&format!("{e}: the chats are kept in memory only"));
                }
            }
            match eng {
                Ok(k) => *app.engine_key.borrow_mut() = Some(hex::encode(k)),
                Err(e) => app.set_status(&format!("{e}: Signal cannot start")),
            }
            app.load_circles();
            let linked = app.account.borrow().is_some();
            if let Some(gate) = paths::read_gate() {
                app.resume_gate(gate);
            } else if linked {
                app.start_signal(None);
            } else {
                app.go(Place::Login);
                // A test aid: ask Signal for a link code at once (nothing links until it is scanned).
                if std::env::var_os("NCC_LINK").is_some() {
                    app.start_link();
                }
            }
        });
    }

    pub fn load_circles(self: &Rc<Self>) {
        let confs = self.conf.borrow().circles.clone();
        *self.circles.borrow_mut() = confs
            .into_iter()
            .map(|conf| {
                let log = CircleLog::open(&conf.group_id);
                Circle { conf, log, members: vec![], can_send: true }
            })
            .collect();
        self.build_rail();
        self.refresh();
    }

    pub fn read_account() -> Option<Account> {
        let v: Value = serde_json::from_slice(&std::fs::read(paths::account_file()).ok()?).ok()?;
        let uuid = v.get("uuid")?.as_str()?.to_string();
        (!uuid.is_empty()).then(|| Account { uuid, number: v.get("number").and_then(Value::as_str).unwrap_or("").to_string() })
    }

    // Once a frame while the donut shows; once a minute, the disappearing messages.
    fn tick(self: &Rc<Self>) {
        let app = self.clone();
        glib::timeout_add_local(Duration::from_millis(40), move || {
            if app.win.is_visible() {
                if app.place.get() == Place::Home {
                    app.donut.queue_draw();
                }
                let t = app.t0.elapsed().as_secs_f64();
                if t % 6.0 < 0.6 {
                    app.logo.queue_draw();
                }
            }
            glib::ControlFlow::Continue
        });
        let app = self.clone();
        glib::timeout_add_local(Duration::from_secs(60), move || {
            let mut changed = false;
            for c in app.circles.borrow_mut().iter_mut() {
                changed |= c.log.prune(now_ms());
            }
            if changed {
                app.refresh();
            }
            glib::ControlFlow::Continue
        });
    }

    // ─── Signal ──────────────────────────────────────────────────────────────

    pub fn start_signal(self: &Rc<Self>, link: Option<String>) {
        let Some(key) = self.engine_key.borrow().clone() else {
            return self.set_status("the keyring did not give the Signal store's key, so Signal cannot start");
        };
        paths::prepare();
        let mut conf = json!({
            "db": paths::engine_dir().join("store.db").to_string_lossy(),
            "key": key,
            "attachments": paths::attachments_dir().to_string_lossy(),
        });
        let linking = link.is_some();
        if let Some(name) = link {
            conf["link"] = json!(name);
        }
        match self.engine.start(&conf) {
            Ok(rx) => {
                let app = self.clone();
                glib::spawn_future_local(async move {
                    while let Ok(line) = rx.recv().await {
                        app.said(&line);
                    }
                });
                if !linking {
                    self.set_status("starting Signal…");
                }
            }
            Err(e) => self.set_status(&e),
        }
    }

    // One line from the engine: a reply, or an event.
    fn said(self: &Rc<Self>, line: &str) {
        let Ok(v) = serde_json::from_str::<Value>(line) else { return };
        if v.get("method").is_none() {
            self.engine.reply(&v);
            return;
        }
        let params = v.get("params").cloned().unwrap_or(json!({}));
        match v["method"].as_str().unwrap_or("") {
            "receive" => {
                if let Some(env) = params.get("envelope") {
                    self.handle(env);
                }
            }
            "linkUri" => {
                if let Some(uri) = params.get("uri").and_then(Value::as_str) {
                    self.show_link_code(uri);
                }
            }
            "account" => {
                let uuid = params.get("uuid").and_then(Value::as_str).unwrap_or("").to_string();
                let number = params.get("number").and_then(Value::as_str).unwrap_or("").to_string();
                let _ = paths::write_private(&paths::account_file(), json!({ "uuid": uuid, "number": number }).to_string().as_bytes());
                *self.account.borrow_mut() = Some(Account { uuid, number });
                let was_linking = self.linking.replace(false);
                self.link_panel.set_visible(false);
                self.set_status("");
                self.after_start();
                if was_linking {
                    self.set_status("Signal is linked. The circles come as Signal syncs; this can take a minute.");
                    self.go(Place::Home);
                }
                self.build_rail();
                self.refresh();
            }
            "exit" => {
                let why = params.get("reason").and_then(Value::as_str).unwrap_or("stopped").to_string();
                if self.engine.remote() {
                    // The gate no longer takes this login: sign in again.
                    self.leave_gate();
                    return self.set_status(&format!("{why}. Sign in with aesthetic.computer again."));
                }
                self.engine.stop();
                let was_linking = self.linking.replace(false);
                if why == "not linked" {
                    let _ = std::fs::remove_file(paths::account_file());
                    *self.account.borrow_mut() = None;
                    self.build_rail();
                    self.set_status("Signal does not know this computer any more. Link it again.");
                    self.go(Place::Login);
                } else if was_linking {
                    self.link_status.set_text(&format!("Linking stopped ({why}). Press Signal to try again."));
                } else if why != "stopped" {
                    self.set_status(&format!("Signal stopped: {why}"));
                }
            }
            "identityChanged" => {
                let who = params.get("uuid").and_then(Value::as_str).unwrap_or("");
                let name = self.people.borrow().name(who, None);
                self.set_status(&format!("{name}'s safety number changed. If you did not expect that, check it in Signal on your phone."));
            }
            "caughtUp" => {
                self.clear_starting();
                if self.status.text().ends_with("trying again…") {
                    self.set_status("");
                }
                if self.circles.borrow().is_empty() {
                    self.list_groups();
                }
            }
            "contacts" => self.list_contacts(),
            "offline" if self.engine.remote() => self.set_status(&format!("{} cannot be reached; trying again…", self.gate_name())),
            "offline" => self.set_status("Signal's connection dropped; trying again…"),
            _ => {}
        }
    }

    fn clear_starting(&self) {
        if self.status.text().starts_with("starting Signal") {
            self.set_status("");
        }
    }

    // Signal answers: say which groups are the club's, and ask for names and groups.
    fn after_start(self: &Rc<Self>) {
        self.name_groups();
        self.list_contacts();
        self.list_groups();
        self.engine.call("requestContacts", json!({}), |_| {});
    }

    // The engine gives out only what is in the club's groups, and writes only to them.
    fn name_groups(&self) {
        let ids: Vec<String> = self.conf.borrow().circles.iter().map(|c| c.group_id.clone()).collect();
        self.engine.call("setGroups", json!({ "ids": ids }), |_| {});
    }

    fn list_contacts(self: &Rc<Self>) {
        let app = self.clone();
        self.engine.call("listContacts", json!({}), move |r| {
            if let Ok(Value::Array(list)) = r {
                app.people.borrow_mut().set_contacts(&list);
            }
            app.clear_starting();
            app.refresh();
        });
    }

    fn list_groups(self: &Rc<Self>) {
        let app = self.clone();
        self.engine.call("listGroups", json!({}), move |r| match r {
            Err(e) => app.set_status(&format!("Signal: {e}")),
            Ok(v) => {
                let groups = v.as_array().cloned().unwrap_or_default();
                app.adopt_groups(&groups);
                if app.circles.borrow().is_empty() {
                    app.set_status("No club groups on this Signal account yet. A new link can take a minute to sync.");
                    let tries = app.group_tries.get();
                    if tries < 20 {
                        app.group_tries.set(tries + 1);
                        let again = app.clone();
                        glib::timeout_add_local_once(Duration::from_secs(20), move || again.list_groups());
                    }
                } else {
                    app.clear_starting();
                    if app.status.text().starts_with("No club groups") {
                        app.set_status("");
                    }
                }
            }
        });
    }

    // The account's groups whose names match the club's patterns; new ones are remembered.
    fn adopt_groups(self: &Rc<Self>, groups: &[Value]) {
        let mut changed = false;
        {
            let mut conf = self.conf.borrow_mut();
            for g in groups {
                let (Some(id), Some(name)) = (g.get("id").and_then(Value::as_str), g.get("name").and_then(Value::as_str)) else { continue };
                if !g.get("isMember").and_then(Value::as_bool).unwrap_or(true) || conf.circles.iter().any(|c| c.group_id == id) {
                    continue;
                }
                let lower = name.to_lowercase();
                if conf.patterns.iter().any(|p| lower.contains(&p.to_lowercase())) {
                    conf.circles.push(describe(id, name));
                    changed = true;
                }
            }
            if changed {
                conf.circles.sort_by(|a, b| (&a.kind, &a.title).cmp(&(&b.kind, &b.title)));
                conf.save();
            }
        }
        if changed {
            self.load_circles();
            self.name_groups();
        }
        let me = self.account.borrow().clone();
        for c in self.circles.borrow_mut().iter_mut() {
            let Some(g) = groups.iter().find(|g| g.get("id").and_then(Value::as_str) == Some(&c.conf.group_id)) else { continue };
            c.members = g.get("members").and_then(Value::as_array).map(|m| m.iter().filter_map(|x| x.get("uuid").and_then(Value::as_str).map(str::to_string)).collect()).unwrap_or_default();
            let admins_only = g.get("permissionSendMessage").and_then(Value::as_str) == Some("ONLY_ADMINS");
            let i_am_admin = me.as_ref().is_some_and(|a| {
                g.get("admins").and_then(Value::as_array).is_some_and(|ad| ad.iter().any(|x| x.get("uuid").and_then(Value::as_str) == Some(&a.uuid)))
            });
            c.can_send = !admins_only || i_am_admin;
        }
        self.build_rail();
        self.refresh();
    }

    // ─── Signal in ───────────────────────────────────────────────────────────

    fn handle(self: &Rc<Self>, env: &Value) {
        let Some(me) = self.account.borrow().as_ref().map(|a| a.uuid.clone()) else { return };
        let src = env.get("sourceUuid").and_then(Value::as_str).unwrap_or("").to_string();
        if let Some(dm) = env.get("dataMessage") {
            self.ingest(dm, &src, env.get("sourceName").and_then(Value::as_str));
        }
        // What this account sent from another device (the phone) comes as a sync.
        if let Some(sent) = env.pointer("/syncMessage/sentMessage") {
            self.ingest(sent, &me, None);
        }
    }

    pub fn ingest(self: &Rc<Self>, dm: &Value, author: &str, name: Option<&str>) {
        let gid = dm.pointer("/groupInfo/groupId").and_then(Value::as_str).unwrap_or("");
        let index = self.circles.borrow().iter().position(|c| c.conf.group_id == gid);
        let (Some(i), Some(ts)) = (index, dm.get("timestamp").and_then(Value::as_i64)) else { return discard(dm) };
        // Deleted for everyone: it goes from here too.
        if let Some(t) = dm.pointer("/remoteDelete/timestamp").and_then(Value::as_i64) {
            if self.circles.borrow_mut()[i].log.remove(t, author) {
                self.refresh();
            }
            return;
        }
        let mut m = Msg { ts, author: author.into(), name: name.map(str::to_string), ..Default::default() };
        if let Some(life) = dm.get("expiresInSeconds").and_then(Value::as_i64).filter(|l| *l > 0) {
            m.expires = Some(ts + life * 1000);
        }
        if let Some(r) = dm.get("reaction") {
            m.kind = Some("reaction".into());
            m.target = r.get("targetSentTimestamp").and_then(Value::as_i64);
            m.emoji = r.get("emoji").and_then(Value::as_str).map(str::to_string);
            m.remove = r.get("isRemove").and_then(Value::as_bool);
        } else {
            m.body = self.with_names(dm.get("message").and_then(Value::as_str).unwrap_or(""), dm.get("mentions"));
            let dir = paths::attachments_dir();
            let atts: Vec<&Value> = dm.get("attachments").and_then(Value::as_array).map(|a| a.iter().filter(|x| x.get("id").and_then(Value::as_str).is_some()).collect()).unwrap_or_default();
            if !atts.is_empty() {
                m.files = Some(atts.iter().map(|a| dir.join(a["id"].as_str().unwrap_or("")).to_string_lossy().into_owned()).collect());
                m.file_names = Some(
                    atts.iter()
                        .map(|a| a.get("filename").and_then(Value::as_str).filter(|f| !f.is_empty()).or(a["id"].as_str()).unwrap_or("").to_string())
                        .collect(),
                );
            }
            let previews: Vec<crate::store::Preview> = dm
                .get("previews")
                .and_then(Value::as_array)
                .map(|ps| {
                    ps.iter()
                        .filter_map(|p| {
                            Some(crate::store::Preview {
                                url: p.get("url")?.as_str()?.to_string(),
                                title: p.get("title").and_then(Value::as_str).unwrap_or("").into(),
                                description: p.get("description").and_then(Value::as_str).unwrap_or("").into(),
                                image: p.pointer("/image/id").and_then(Value::as_str).map(|id| dir.join(id).to_string_lossy().into_owned()),
                            })
                        })
                        .collect()
                })
                .unwrap_or_default();
            if !previews.is_empty() {
                m.previews = Some(previews);
            }
            m.quote = dm.pointer("/quote/text").and_then(Value::as_str).map(str::to_string);
            if m.body.is_empty() && m.files.is_none() {
                return;
            }
        }
        let is_message = m.kind.is_none();
        let body = m.body.clone();
        if !self.circles.borrow_mut()[i].log.add(m) {
            return;
        }
        // A new message from someone else is a notification, unless its chat is the one being read
        // (and not the old messages that a fresh link catches up on).
        let me = self.account.borrow().as_ref().map(|a| a.uuid.clone()).unwrap_or_default();
        let reading = self.win.is_active() && self.place.get() == Place::Circle(i);
        let fresh = (now_ms() - ts).abs() < 120_000;
        if is_message && author != me && fresh && !reading {
            let title = self.circles.borrow()[i].conf.title.clone();
            let who = self.people.borrow().name(author, name);
            self.notify(&title, gid, &who, if body.is_empty() { "sent a picture or a file" } else { &body });
        }
        self.refresh();
        if reading {
            self.mark_read(i);
        }
    }

    // Mentions come as ranges (in UTF-16 units) over a placeholder; they read as "@Name".
    fn with_names(&self, body: &str, mentions: Option<&Value>) -> String {
        let Some(list) = mentions.and_then(Value::as_array) else { return body.to_string() };
        let mut units: Vec<u16> = body.encode_utf16().collect();
        let mut ms: Vec<(usize, usize, String)> = list
            .iter()
            .filter_map(|m| Some((m.get("start")?.as_u64()? as usize, m.get("length")?.as_u64()? as usize, m.get("uuid")?.as_str()?.to_string())))
            .collect();
        ms.sort_by(|a, b| b.0.cmp(&a.0));
        for (start, len, uuid) in ms {
            if start + len > units.len() {
                continue;
            }
            let name: Vec<u16> = format!("@{}", self.people.borrow().name(&uuid, None)).encode_utf16().collect();
            units.splice(start..start + len, name);
        }
        String::from_utf16_lossy(&units)
    }

    fn notify(&self, chat: &str, gid: &str, who: &str, words: &str) {
        let n = gio::Notification::new(&format!("{who} in {chat}"));
        n.set_body(Some(&words.chars().take(240).collect::<String>()));
        n.set_default_action_and_target_value("app.open-chat", Some(&gid.to_variant()));
        self.gapp.send_notification(Some(&format!("chat-{gid}")), &n);
    }

    pub fn mark_read(self: &Rc<Self>, i: usize) {
        let Some((gid, last)) = self.circles.borrow().get(i).and_then(|c| Some((c.conf.group_id.clone(), c.log.msgs.last()?.ts))) else { return };
        let mut state = self.state.borrow_mut();
        if state.read.get(&gid) != Some(&last) {
            state.read.insert(gid, last);
            state.save();
            drop(state);
            self.update_badges();
        }
    }

    pub fn unread(&self, i: usize) -> usize {
        let circles = self.circles.borrow();
        let Some(c) = circles.get(i) else { return 0 };
        let since = self.state.borrow().read.get(&c.conf.group_id).copied().unwrap_or(0);
        let me = self.account.borrow().as_ref().map(|a| a.uuid.clone()).unwrap_or_default();
        c.log.unread(since, &me)
    }

    // ─── Signal out ──────────────────────────────────────────────────────────

    // The message goes into the ledger at once, glimmering, and leaves the
    // composer. When Signal has it, it lands (it is logged). If Signal refuses
    // it, or says nothing for 40 seconds, it goes back into the composer.
    pub fn send(self: &Rc<Self>) {
        let Place::Circle(i) = self.place.get() else { return };
        let text = self.composer.text().trim().to_string();
        if text.is_empty() {
            return;
        }
        let Some(me) = self.account.borrow().as_ref().map(|a| a.uuid.clone()) else {
            return self.set_status("Link Signal to write here.");
        };
        let (gid, can_send) = {
            let c = &self.circles.borrow()[i];
            (c.conf.group_id.clone(), c.can_send)
        };
        if !can_send {
            return self.set_status("Only the group's admins write here.");
        }
        let mentions = self.mention_ranges(&text);
        self.chosen.borrow_mut().clear();
        let temp = now_ms();
        self.pending.borrow_mut().entry(gid.clone()).or_default().push(Msg { ts: temp, author: me.clone(), body: text.clone(), kind: Some("pending".into()), ..Default::default() });
        self.composer.set_text("");
        self.set_status("");
        self.refresh();

        let settled = Rc::new(Cell::new(false));
        let gave_up = Rc::new(Cell::new(false));
        let back: Rc<dyn Fn(String)> = {
            let (app, gid, text) = (self.clone(), gid.clone(), text.clone());
            Rc::new(move |why: String| {
                if let Some(v) = app.pending.borrow_mut().get_mut(&gid) {
                    v.retain(|m| m.ts != temp);
                }
                if app.composer.text().is_empty() {
                    app.composer.set_text(&text);
                }
                app.set_status(&format!("not sent ({why}); your words are back in the composer"));
                app.refresh();
            })
        };
        let land: Rc<dyn Fn(i64)> = {
            let (app, gid, text, me, gave_up) = (self.clone(), gid.clone(), text.clone(), me.clone(), gave_up.clone());
            Rc::new(move |ts: i64| {
                if let Some(v) = app.pending.borrow_mut().get_mut(&gid) {
                    v.retain(|m| m.ts != temp);
                }
                let at = app.circles.borrow().iter().position(|c| c.conf.group_id == gid);
                let Some(at) = at else { return };
                app.circles.borrow_mut()[at].log.add(Msg { ts, author: me.clone(), body: text.clone(), ..Default::default() });
                // it landed after it was given up: take the copy out of the composer again
                if gave_up.get() && app.composer.text() == text.as_str() {
                    app.composer.set_text("");
                }
                app.set_status("");
                app.refresh();
                app.mark_read(at);
            })
        };
        if self.demo {
            // The demo sends nothing: the message lands on its own.
            glib::timeout_add_local_once(Duration::from_millis(900), move || land(now_ms()));
            return;
        }
        let mut params = json!({ "groupId": gid, "message": text });
        if !mentions.is_empty() {
            params["mention"] = json!(mentions);
        }
        {
            let (settled, gave_up, back) = (settled.clone(), gave_up.clone(), back.clone());
            self.engine.call("send", params, move |r| {
                settled.set(true);
                match r {
                    Err(e) => {
                        if !gave_up.get() {
                            back(e)
                        }
                    }
                    Ok(v) => land(v.get("timestamp").and_then(Value::as_i64).unwrap_or(temp)),
                }
            });
        }
        glib::timeout_add_local_once(Duration::from_secs(40), move || {
            if !settled.get() {
                gave_up.set(true);
                back("Signal did not answer".into());
            }
        });
    }

    // "start:length:uuid" for each "@Name" picked from the list, in UTF-16 units.
    fn mention_ranges(&self, text: &str) -> Vec<String> {
        let units: Vec<u16> = text.encode_utf16().collect();
        let mut out = vec![];
        for (name, uuid) in self.chosen.borrow().iter() {
            let needle: Vec<u16> = format!("@{name}").encode_utf16().collect();
            let mut at = 0;
            while at + needle.len() <= units.len() {
                if units[at..at + needle.len()] == needle[..] {
                    out.push(format!("{at}:{}:{uuid}", needle.len()));
                    at += needle.len();
                } else {
                    at += 1;
                }
            }
        }
        out
    }

    // Who can be named with "@" in a circle: its members, by name.
    pub fn mentionable(&self, i: usize) -> Vec<(String, String)> {
        let me = self.account.borrow().as_ref().map(|a| a.uuid.clone()).unwrap_or_default();
        let people = self.people.borrow();
        let mut out: Vec<(String, String)> = self.circles.borrow().get(i).map(|c| c.members.clone()).unwrap_or_default().into_iter()
            .filter(|u| *u != me)
            .map(|u| (people.name(&u, None), u))
            .filter(|(n, _)| n != "someone")
            .collect();
        out.sort();
        out
    }

    // ─── the Signal link ─────────────────────────────────────────────────────

    pub fn start_link(self: &Rc<Self>) {
        if self.demo {
            self.link_panel.set_visible(true);
            self.show_link_code("sgnl://linkdevice?uuid=demo-only-this-code-links-nothing&pub_key=demo");
            return;
        }
        self.engine.stop();
        self.linking.set(true);
        self.link_panel.set_visible(true);
        self.qr.set_paintable(gtk::gdk::Paintable::NONE);
        self.link_status.set_text("Asking Signal for a code…");
        let host = glib::host_name().to_string();
        let name: String = format!("NCCd on {host}").chars().filter(|c| !c.is_control()).take(50).collect();
        self.start_signal(Some(name));
    }

    pub fn cancel_link(self: &Rc<Self>) {
        if self.linking.replace(false) {
            self.engine.stop();
        }
        self.link_panel.set_visible(false);
        if self.account.borrow().is_some() && !self.engine.running() {
            self.start_signal(None);
        }
    }

    fn show_link_code(&self, uri: &str) {
        if let Some(tex) = crate::draw::qr_texture(uri, 6) {
            self.qr.set_paintable(Some(&tex));
        }
        self.link_status.set_text("Scan this with Signal on your phone. The code works for a few minutes.");
    }

    pub fn unlink(self: &Rc<Self>) {
        if self.engine.remote() || paths::read_gate().is_some() {
            return self.sign_out_gate();
        }
        let dialog = adw::AlertDialog::new(
            Some("Unlink Signal?"),
            Some("This computer stops being one of your Signal devices, and its Signal keys are deleted. The chats it kept stay sealed in its log."),
        );
        dialog.add_responses(&[("cancel", "Cancel"), ("unlink", "Unlink")]);
        dialog.set_response_appearance("unlink", adw::ResponseAppearance::Destructive);
        dialog.set_default_response(Some("cancel"));
        dialog.set_close_response("cancel");
        let app = self.clone();
        dialog.connect_response(None, move |_, response| {
            if response != "unlink" {
                return;
            }
            let after = app.clone();
            app.engine.call("unlink", json!({}), move |r| {
                if let Err(e) = r {
                    return after.set_status(&format!("Signal did not unlink this computer ({e})"));
                }
                after.engine.stop();
                let _ = std::fs::remove_file(paths::account_file());
                *after.account.borrow_mut() = None;
                after.build_rail();
                after.go(Place::Login);
                after.set_status("Signal is unlinked.");
            });
        });
        dialog.present(Some(&self.win));
    }

    // ─── Signal through a gate (../gate) ────────────────────────────────────

    // "jasellite", from https://jasellite.aesthetic.computer/nccd
    pub fn gate_name(&self) -> String {
        let url = paths::read_gate().or_else(|| self.conf.borrow().gate()).unwrap_or_default();
        let host = url.trim_start_matches("https://").split(['/', ':']).next().unwrap_or("").to_string();
        host.split('.').next().filter(|h| !h.is_empty()).unwrap_or("the gate").to_string()
    }

    // At launch: the kept aesthetic.computer login, then the gate.
    fn resume_gate(self: &Rc<Self>, gate: String) {
        self.set_status(&format!("reaching {}…", self.gate_name()));
        let (tx, rx) = async_channel::bounded(1);
        std::thread::spawn(move || {
            let _ = tx.send_blocking(aclogin::resume());
        });
        let app = self.clone();
        glib::spawn_future_local(async move {
            match rx.recv().await {
                Ok(Ok(Some(session))) => app.start_gate(&gate, session),
                Ok(Ok(None)) => {
                    app.leave_gate();
                    app.set_status("Sign in with aesthetic.computer again to use your Signal through the gate.");
                }
                Ok(Err(e)) => {
                    app.go(Place::Login);
                    app.set_status(&e);
                }
                Err(_) => {}
            }
        });
    }

    fn start_gate(self: &Rc<Self>, gate: &str, session: aclogin::Session) {
        self.engine.stop();
        let session = Arc::new(session);
        self.club_login(gate.to_string(), session.clone(), false);
        match self.engine.start_remote(gate, session, paths::attachments_dir()) {
            Ok(rx) => {
                let app = self.clone();
                glib::spawn_future_local(async move {
                    while let Ok(line) = rx.recv().await {
                        app.said(&line);
                    }
                });
                self.set_status(&format!("reaching {}…", self.gate_name()));
                self.build_rail();
            }
            Err(e) => self.set_status(&e),
        }
    }

    // The club's wiki and code, signed in by the gate as its owner
    // (../gate/nela.mjs): its cookies go into this window's web session, so
    // the club's login page never shows here.
    fn club_login(self: &Rc<Self>, gate: String, session: Arc<aclogin::Session>, fresh: bool) {
        let (tx, rx) = async_channel::bounded(1);
        std::thread::spawn(move || {
            let _ = tx.send_blocking(crate::engine::nela(&gate, &session, fresh));
        });
        let app = self.clone();
        glib::spawn_future_local(async move {
            match rx.recv().await {
                Ok(Ok(Some(v))) => app.take_club_login(&v),
                Ok(Ok(None)) | Err(_) => {}
                Ok(Err(e)) => eprintln!("nccd: the club's login through {}: {e}", app.gate_name()),
            }
        });
    }

    fn take_club_login(self: &Rc<Self>, v: &Value) {
        let Some(manager) = self.wiki.network_session().and_then(|s| s.cookie_manager()) else { return };
        let mut kept = Vec::new();
        for c in v["cookies"].as_array().into_iter().flatten() {
            let (Some(name), Some(value), Some(domain)) = (c["name"].as_str(), c["value"].as_str(), c["domain"].as_str()) else {
                continue;
            };
            // a leading dot makes it the domain's and its subdomains' (Domain=); none, the host's alone
            let domain = if c["hostOnly"].as_bool().unwrap_or(true) { domain.to_string() } else { format!(".{domain}") };
            let mut cookie = webkit::soup::Cookie::new(name, value, &domain, c["path"].as_str().unwrap_or("/"), -1);
            if let Some(t) = c["expires"].as_i64() {
                if let Ok(d) = glib::DateTime::from_unix_utc(t) {
                    cookie.set_expires(&d);
                }
            }
            cookie.set_secure(c["secure"].as_bool().unwrap_or(false));
            cookie.set_http_only(c["httpOnly"].as_bool().unwrap_or(false));
            match c["sameSite"].as_str().map(str::to_ascii_lowercase).as_deref() {
                Some("strict") => cookie.set_same_site_policy(webkit::soup::SameSitePolicy::Strict),
                Some("lax") => cookie.set_same_site_policy(webkit::soup::SameSitePolicy::Lax),
                Some("none") => cookie.set_same_site_policy(webkit::soup::SameSitePolicy::None),
                _ => {}
            }
            kept.push(cookie);
        }
        if kept.is_empty() {
            return;
        }
        let left = Rc::new(Cell::new(kept.len()));
        for cookie in &kept {
            let (app, left) = (self.clone(), left.clone());
            manager.add_cookie(cookie, gio::Cancellable::NONE, move |_| {
                left.set(left.get() - 1);
                if left.get() == 0 {
                    // a pane that showed the club's login page shows it signed in
                    if app.wiki_loaded.get() {
                        app.wiki.reload();
                    }
                    if app.code_loaded.get() {
                        app.code.reload();
                    }
                }
            });
        }
        *self.club_cookies.borrow_mut() = kept;
    }

    // The login page's button: sign in with aesthetic.computer in the browser.
    pub fn sign_in_gate(self: &Rc<Self>) {
        let Some(gate) = self.conf.borrow().gate() else { return };
        if self.demo {
            return self.set_status("The demo signs in nowhere.");
        }
        if let Some(cancel) = self.signing_in.borrow_mut().take() {
            cancel.store(true, Ordering::Relaxed);
        }
        let pending = match aclogin::begin() {
            Ok(p) => p,
            Err(e) => return self.set_status(&e),
        };
        if self.linking.get() {
            self.cancel_link();
        }
        gtk::UriLauncher::new(&pending.url).launch(Some(&self.win), gio::Cancellable::NONE, |_| {});
        self.set_status("Sign in with aesthetic.computer in your browser, then come back here.");
        let cancel = Arc::new(AtomicBool::new(false));
        *self.signing_in.borrow_mut() = Some(cancel.clone());
        let (tx, rx) = async_channel::bounded(1);
        std::thread::spawn(move || {
            let _ = tx.send_blocking(aclogin::finish(pending, &cancel));
        });
        let app = self.clone();
        glib::spawn_future_local(async move {
            let Ok(result) = rx.recv().await else { return };
            app.signing_in.borrow_mut().take();
            match result {
                Ok(session) => {
                    let _ = paths::write_private(&paths::gate_file(), json!({ "gate": gate }).to_string().as_bytes());
                    app.start_gate(&gate, session);
                    app.go(Place::Home);
                }
                Err(e) => app.set_status(&e),
            }
        });
    }

    fn sign_out_gate(self: &Rc<Self>) {
        let name = self.gate_name();
        let dialog = adw::AlertDialog::new(
            Some(&format!("Sign out of {name}?")),
            Some(&format!("This computer stops using your Signal and the club's login through {name}. {name} stays linked; the chats this computer kept stay sealed in its log.")),
        );
        dialog.add_responses(&[("cancel", "Cancel"), ("out", "Sign out")]);
        dialog.set_response_appearance("out", adw::ResponseAppearance::Destructive);
        dialog.set_default_response(Some("cancel"));
        dialog.set_close_response("cancel");
        let app = self.clone();
        dialog.connect_response(None, move |_, response| {
            if response == "out" {
                app.leave_gate();
                app.set_status(&format!("Signed out of {name}."));
            }
        });
        dialog.present(Some(&self.win));
    }

    // Stop using the gate, and forget its login.
    fn leave_gate(self: &Rc<Self>) {
        self.engine.stop();
        let given = std::mem::take(&mut *self.club_cookies.borrow_mut());
        if let Some(manager) = self.wiki.network_session().and_then(|s| s.cookie_manager()) {
            for cookie in &given {
                manager.delete_cookie(cookie, gio::Cancellable::NONE, |_| {});
            }
        }
        std::thread::spawn(aclogin::forget);
        let _ = std::fs::remove_file(paths::gate_file());
        let _ = std::fs::remove_file(paths::account_file());
        *self.account.borrow_mut() = None;
        self.build_rail();
        self.go(Place::Login);
    }

    // ─── updates ─────────────────────────────────────────────────────────────

    fn check_update_later(self: &Rc<Self>, wait: Duration) {
        let app = self.clone();
        glib::timeout_add_local_once(wait, move || {
            let (tx, rx) = async_channel::bounded(1);
            std::thread::spawn(move || {
                let _ = tx.send_blocking(updater::check());
            });
            let after = app.clone();
            glib::spawn_future_local(async move {
                if let Ok(Ok(Some(u))) = rx.recv().await {
                    *after.update.borrow_mut() = Some(u);
                    after.build_rail();
                }
                after.check_update_later(Duration::from_secs(30 * 60));
            });
        });
    }

    pub fn take_update(self: &Rc<Self>) {
        let Some(u) = self.update.borrow().clone() else { return };
        // Not installed from the package: the download page has it.
        if std::env::current_exe().ok().map(|p| p != std::path::Path::new(updater::INSTALLED)).unwrap_or(true) {
            gtk::UriLauncher::new("https://aesthetic.computer/nccd").launch(Some(&self.win), gio::Cancellable::NONE, |_| {});
            return;
        }
        self.set_status(&format!("downloading NCCd {}…", u.version));
        let (tx, rx) = async_channel::bounded(1);
        std::thread::spawn(move || {
            let result = updater::fetch(&u).and_then(|path| updater::install(&path));
            let _ = tx.send_blocking(result);
        });
        let app = self.clone();
        glib::spawn_future_local(async move {
            match rx.recv().await {
                Ok(Ok(())) => {
                    app.relaunch.set(true);
                    app.gapp.quit();
                }
                Ok(Err(e)) => app.set_status(&format!("the update did not install: {e}")),
                Err(_) => {}
            }
        });
    }

    // ─── actions ─────────────────────────────────────────────────────────────

    fn actions(self: &Rc<Self>) {
        let add = |name: &str, f: Box<dyn Fn()>| {
            let a = gio::SimpleAction::new(name, None);
            a.connect_activate(move |_, _| f());
            self.gapp.add_action(&a);
        };
        let app = self.clone();
        add("zoom-in", Box::new(move || app.zoom(0.1)));
        let app = self.clone();
        add("zoom-out", Box::new(move || app.zoom(-0.1)));
        let app = self.clone();
        add("zoom-reset", Box::new(move || app.zoom(0.0)));
        let app = self.clone();
        add("link", Box::new(move || app.go(Place::Login)));
        let app = self.clone();
        add("unlink", Box::new(move || app.unlink()));
        let app = self.clone();
        add("about", Box::new(move || app.about()));
        let app = self.clone();
        add("quit", Box::new(move || app.gapp.quit()));
        self.gapp.set_accels_for_action("app.zoom-in", &["<Control>plus", "<Control>equal"]);
        self.gapp.set_accels_for_action("app.zoom-out", &["<Control>minus"]);
        self.gapp.set_accels_for_action("app.zoom-reset", &["<Control>0"]);
        self.gapp.set_accels_for_action("app.quit", &["<Control>q"]);

        // A notification opens its chat.
        let open = gio::SimpleAction::new("open-chat", Some(glib::VariantTy::STRING));
        let app = self.clone();
        open.connect_activate(move |_, param| {
            let Some(gid) = param.and_then(|p| p.get::<String>()) else { return };
            let at = app.circles.borrow().iter().position(|c| c.conf.group_id == gid);
            if let Some(i) = at {
                app.go(Place::Circle(i));
            }
            app.win.present();
        });
        self.gapp.add_action(&open);
    }

    fn zoom(self: &Rc<Self>, step: f64) {
        {
            let mut state = self.state.borrow_mut();
            state.zoom = if step == 0.0 { 1.0 } else { (state.zoom + step).clamp(0.6, 2.4) };
            state.save();
        }
        self.apply_css();
        self.layout_tokens_later();
    }

    fn about(&self) {
        let about = adw::AboutDialog::builder()
            .application_name("NCCd")
            .application_icon("computer.aesthetic.nccd")
            .version(updater::this_version())
            .developer_name("Aesthetic Computer")
            .website("https://aesthetic.nela.computer/nccd/")
            .comments("The NELA Computer Club's circles, chat and wiki in one window. The d is for donut.")
            .license_type(gtk::License::Agpl30Only)
            .build();
        about.present(Some(&self.win));
    }

    pub fn set_status(&self, text: &str) {
        self.status.set_text(text);
        self.home_status.set_text(text);
        self.status.set_visible(!text.is_empty());
    }
}

// A message that is not the club's: nothing of it is shown or kept. The engine
// has already put its pictures and files on disk, so they are deleted here.
fn discard(dm: &Value) {
    let dir = paths::attachments_dir();
    let mut ids: Vec<&str> = dm.get("attachments").and_then(Value::as_array).map(|a| a.iter().filter_map(|x| x.get("id").and_then(Value::as_str)).collect()).unwrap_or_default();
    ids.extend(dm.get("previews").and_then(Value::as_array).map(|a| a.iter().filter_map(|p| p.pointer("/image/id").and_then(Value::as_str)).collect::<Vec<_>>()).unwrap_or_default());
    for id in ids.into_iter().filter(|id| !id.contains('/') && !id.starts_with('.')) {
        let _ = std::fs::remove_file(dir.join(id));
    }
}

// "📢 [Announce] Computer Club" → Announce (commons);
// "NCC Infrastructure Subcommittee" → Infra (circle).
pub fn describe(id: &str, name: &str) -> CircleConf {
    if let (Some(a), Some(b)) = (name.find('['), name.find(']')) {
        if a < b {
            let t = capitalize(name[a + 1..b].trim());
            return CircleConf { group_id: id.into(), name: name.into(), title: t, kind: "commons".into(), role_key: None };
        }
    }
    let drop = ["ncc", "nela", "computer", "club", "committee", "subcommittee", "circle", "the"];
    let words: Vec<&str> = name.split(|c: char| !c.is_alphabetic()).filter(|w| !w.is_empty() && !drop.contains(&w.to_lowercase().as_str())).collect();
    let mut t = capitalize(words.first().copied().unwrap_or(name));
    if t.to_lowercase().starts_with("infra") {
        t = "Infra".into();
    }
    CircleConf { group_id: id.into(), name: name.into(), title: t.clone(), kind: "circle".into(), role_key: Some(t) }
}

fn capitalize(s: &str) -> String {
    s.split(' ')
        .map(|w| {
            let mut c = w.chars();
            match c.next() {
                Some(f) => f.to_uppercase().collect::<String>() + &c.as_str().to_lowercase(),
                None => String::new(),
            }
        })
        .collect::<Vec<_>>()
        .join(" ")
}

#[cfg(test)]
mod tests {
    #[test]
    fn group_names_become_titles() {
        let a = super::describe("x", "📢 [Announce] Computer Club");
        assert_eq!((a.title.as_str(), a.kind.as_str()), ("Announce", "commons"));
        let b = super::describe("y", "NCC Infrastructure Subcommittee");
        assert_eq!((b.title.as_str(), b.kind.as_str()), ("Infra", "circle"));
        let c = super::describe("z", "NCC Events Circle");
        assert_eq!(c.title, "Events");
    }
}
