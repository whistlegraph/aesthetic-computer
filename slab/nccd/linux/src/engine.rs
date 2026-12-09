// engine.rs — the app's side of the Signal engine (../engine), or of a gate.
//
// The engine runs on a thread of its own. Requests go in as JSON lines; its
// replies and events come back as JSON lines through a C callback, on the
// engine's thread. The callback only puts the line on a channel; the app reads
// the channel on GTK's main loop, so every line is handled where the window is.
//
// With a gate (../gate) there is no engine here: the Signal device is on
// another computer. Requests go to the gate over HTTPS, its events come by
// long-polling, and both arrive on the same channel as the same lines, so the
// app reads them as it reads its own engine. Pictures and files are fetched
// into the attachments folder before the message that names them is passed on.

use serde_json::{json, Value};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::ffi::{c_char, c_void, CStr, CString};
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::Arc;
use std::time::Duration;

use crate::aclogin::{Session, ENDED};

use nccd_engine::{nccd_engine_request, nccd_engine_start, nccd_engine_stop, NccdEngine};

type Sender = async_channel::Sender<String>;
type Done = Box<dyn FnOnce(Result<Value, String>)>;

extern "C" fn said(ctx: *mut c_void, line: *const c_char) {
    if ctx.is_null() || line.is_null() {
        return;
    }
    // Safety: ctx is the Sender that `start` leaked; it lives until `stop` has
    // joined the engine's thread. The line is valid for this call only.
    let (tx, text) = unsafe { (&*(ctx as *const Sender), CStr::from_ptr(line).to_string_lossy().into_owned()) };
    let _ = tx.send_blocking(text);
}

#[derive(Default)]
pub struct Engine {
    ptr: Cell<usize>, // *mut NccdEngine, 0 when stopped
    ctx: Cell<usize>, // *mut Sender
    pending: RefCell<HashMap<String, Done>>,
    next: Cell<u64>,
    remote: RefCell<Option<Remote>>,
}

// Signal through a gate.
struct Remote {
    base: String,
    session: Arc<Session>,
    tx: Sender,
    stop: Arc<AtomicBool>,
    groups: Arc<AtomicU64>, // how many groups the app has named; the events wait for the first
}

impl Engine {
    pub fn running(&self) -> bool {
        self.ptr.get() != 0 || self.remote.borrow().is_some()
    }

    // true while Signal is the gate's.
    pub fn remote(&self) -> bool {
        self.remote.borrow().is_some()
    }

    pub fn start_remote(&self, base: &str, session: Arc<Session>, attachments: PathBuf) -> Result<async_channel::Receiver<String>, String> {
        if self.running() {
            return Err("Signal is already running".into());
        }
        let (tx, rx) = async_channel::unbounded();
        let stop = Arc::new(AtomicBool::new(false));
        let groups = Arc::new(AtomicU64::new(0));
        let base = base.trim_end_matches('/').to_string();
        {
            let (base, session, tx, stop, groups) = (base.clone(), session.clone(), tx.clone(), stop.clone(), groups.clone());
            std::thread::spawn(move || poll(&base, &session, &attachments, &tx, &stop, &groups));
        }
        *self.remote.borrow_mut() = Some(Remote { base, session, tx, stop, groups });
        Ok(rx)
    }

    // config: {"db", "key", "attachments", "link"?}. The receiver gets every line.
    pub fn start(&self, config: &Value) -> Result<async_channel::Receiver<String>, String> {
        if self.running() {
            return Err("Signal is already running".into());
        }
        let (tx, rx) = async_channel::unbounded();
        let ctx = Box::into_raw(Box::new(tx));
        let text = CString::new(config.to_string()).map_err(|_| "the engine's config is not text")?;
        let made = unsafe { nccd_engine_start(text.as_ptr(), said, ctx as *mut c_void) };
        if made.is_null() {
            drop(unsafe { Box::from_raw(ctx) });
            return Err("the Signal engine did not start".into());
        }
        self.ptr.set(made as usize);
        self.ctx.set(ctx as usize);
        Ok(rx)
    }

    // No line comes after this returns. Requests still waiting get an error.
    pub fn stop(&self) {
        if let Some(r) = self.remote.borrow_mut().take() {
            r.stop.store(true, Ordering::SeqCst);
        }
        let ptr = self.ptr.replace(0);
        if ptr != 0 {
            unsafe { nccd_engine_stop(ptr as *mut NccdEngine) };
        }
        let ctx = self.ctx.replace(0);
        if ctx != 0 {
            drop(unsafe { Box::from_raw(ctx as *mut Sender) }); // the receiver sees the channel close
        }
        let waiting: Vec<Done> = self.pending.borrow_mut().drain().map(|(_, d)| d).collect();
        for done in waiting {
            done(Err("Signal stopped".into()));
        }
    }

    pub fn call(&self, method: &str, params: Value, done: impl FnOnce(Result<Value, String>) + 'static) {
        if !self.running() {
            return done(Err("Signal is not running".into()));
        }
        let id = (self.next.get() + 1).to_string();
        self.next.set(self.next.get() + 1);
        let req = json!({ "jsonrpc": "2.0", "id": id, "method": method, "params": params });
        if let Some(r) = self.remote.borrow().as_ref() {
            if method == "setGroups" {
                let n = req.pointer("/params/ids").and_then(Value::as_array).map_or(0, |a| a.len()) as u64;
                r.groups.fetch_max(n, Ordering::SeqCst);
                // groups named: the poll starts again from the oldest kept message, for any it had not named
                if n > 0 {
                    r.groups.fetch_or(1 << 63, Ordering::SeqCst);
                }
            }
            self.pending.borrow_mut().insert(id.clone(), Box::new(done));
            let (url, session, tx, stop) = (format!("{}/rpc", r.base), r.session.clone(), r.tx.clone(), r.stop.clone());
            std::thread::spawn(move || {
                let reply = match fetch(&agent(30), &url, &session, Some(&req)) {
                    Ok(v) => v,
                    Err(e) => json!({ "jsonrpc": "2.0", "id": id, "error": { "message": e.to_string() } }),
                };
                if !stop.load(Ordering::SeqCst) {
                    let _ = tx.send_blocking(reply.to_string());
                }
            });
            return;
        }
        let Ok(text) = CString::new(req.to_string()) else { return done(Err("the request is not text".into())) };
        if unsafe { nccd_engine_request(self.ptr.get() as *mut NccdEngine, text.as_ptr()) } != 0 {
            return done(Err("Signal did not take the request".into()));
        }
        self.pending.borrow_mut().insert(id, Box::new(done));
    }

    // A reply to one of our requests: its callback runs, and true comes back.
    pub fn reply(&self, v: &Value) -> bool {
        let Some(id) = v.get("id") else { return false };
        let id = match id {
            Value::String(s) => s.clone(),
            other => other.to_string(),
        };
        let Some(done) = self.pending.borrow_mut().remove(&id) else { return true };
        match v.get("error") {
            Some(e) => done(Err(e.get("message").and_then(Value::as_str).unwrap_or("Signal error").to_string())),
            None => done(Ok(v.get("result").cloned().unwrap_or(Value::Null))),
        }
        true
    }
}

// ─── through a gate ─────────────────────────────────────────────────────────

enum Fail {
    Ended(String), // sign in again
    Net(String),
}

impl std::fmt::Display for Fail {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Fail::Ended(s) | Fail::Net(s) => f.write_str(s),
        }
    }
}

fn agent(secs: u64) -> ureq::Agent {
    ureq::Agent::config_builder().timeout_global(Some(Duration::from_secs(secs))).build().into()
}

// One request to the gate, with the login; a refused token is renewed once.
fn fetch(agent: &ureq::Agent, url: &str, session: &Session, body: Option<&Value>) -> Result<Value, Fail> {
    for first in [true, false] {
        let bearer = session.bearer().map_err(|e| if e == ENDED { Fail::Ended(e) } else { Fail::Net(e) })?;
        let auth = format!("Bearer {bearer}");
        let res = match body {
            Some(b) => agent.post(url).header("Authorization", &auth).header("Content-Type", "application/json").send(b.to_string()),
            None => agent.get(url).header("Authorization", &auth).call(),
        };
        match res {
            Ok(mut r) => {
                let text = r.body_mut().with_config().limit(64 << 20).read_to_string().map_err(|e| Fail::Net(e.to_string()))?;
                return serde_json::from_str(&text).map_err(|e| Fail::Net(e.to_string()));
            }
            Err(ureq::Error::StatusCode(401)) if first => session.stale(),
            Err(ureq::Error::StatusCode(401)) => return Err(Fail::Ended("the gate did not take this aesthetic.computer login".into())),
            Err(ureq::Error::StatusCode(c)) => return Err(Fail::Net(format!("the gate answered {c}"))),
            Err(e) => return Err(Fail::Net(format!("the gate did not answer ({e})"))),
        }
    }
    unreachable!()
}

// The owner's club login, if the gate keeps one (../gate/nela.mjs): {cookies,
// hosts} for the wiki, Authentik and the forge. None when it keeps none.
pub fn nela(base: &str, session: &Session, fresh: bool) -> Result<Option<Value>, String> {
    let url = format!("{}/nela{}", base.trim_end_matches('/'), if fresh { "?fresh=1" } else { "" });
    match fetch(&agent(90), &url, session, None) {
        Ok(v) => Ok(Some(v)),
        Err(Fail::Net(e)) if e == "the gate answered 404" => Ok(None),
        Err(e) => Err(e.to_string()),
    }
}

fn event(method: &str, params: Value) -> String {
    json!({ "jsonrpc": "2.0", "method": method, "params": params }).to_string()
}

// Who the account is, then the club's messages as they come.
fn poll(base: &str, session: &Session, attachments: &PathBuf, tx: &Sender, stop: &AtomicBool, groups: &AtomicU64) {
    let say = |line: String| {
        if !stop.load(Ordering::SeqCst) {
            let _ = tx.send_blocking(line);
        }
    };
    let agent = agent(45);
    let mut offline = false;
    let mut wait = 2;
    let hello = loop {
        if stop.load(Ordering::SeqCst) {
            return;
        }
        match fetch(&agent, &format!("{base}/hello"), session, None) {
            Ok(v) => break v,
            Err(Fail::Ended(why)) => return say(event("exit", json!({ "reason": why }))),
            Err(Fail::Net(why)) => pause(&say, &mut offline, &mut wait, &why),
        }
    };
    say(event("account", json!({ "uuid": hello["uuid"], "number": hello["number"] })));
    // The app names the club's groups first; a message of a group it has not named would be lost.
    while groups.load(Ordering::SeqCst) == 0 {
        if stop.load(Ordering::SeqCst) {
            return;
        }
        std::thread::sleep(Duration::from_millis(200));
    }
    let mut after = 0u64;
    let mut caught = false;
    loop {
        if stop.load(Ordering::SeqCst) {
            return;
        }
        if groups.fetch_and(!(1 << 63), Ordering::SeqCst) & (1 << 63) != 0 {
            after = 0;
        }
        match fetch(&agent, &format!("{base}/events?after={after}"), session, None) {
            Ok(v) => {
                offline = false;
                wait = 2;
                for line in v.get("events").and_then(Value::as_array).into_iter().flatten().filter_map(Value::as_str) {
                    if let Ok(ev) = serde_json::from_str::<Value>(line) {
                        fetch_files(&agent, base, session, attachments, &ev);
                    }
                    say(line.to_string());
                }
                after = v.get("seq").and_then(Value::as_u64).unwrap_or(after);
                if !caught {
                    caught = true;
                    say(event("caughtUp", json!({})));
                }
            }
            Err(Fail::Ended(why)) => return say(event("exit", json!({ "reason": why }))),
            Err(Fail::Net(why)) => pause(&say, &mut offline, &mut wait, &why),
        }
    }
}

// The gate cannot be reached: say so once, and wait longer each time (30 s at most).
fn pause(say: &dyn Fn(String), offline: &mut bool, wait: &mut u64, why: &str) {
    if !*offline {
        *offline = true;
        eprintln!("nccd: {why}");
        say(event("offline", json!({})));
    }
    std::thread::sleep(Duration::from_secs(*wait));
    *wait = (*wait * 2).min(30);
}

// The pictures and files a message names, into the attachments folder (once each).
fn fetch_files(agent: &ureq::Agent, base: &str, session: &Session, dir: &PathBuf, ev: &Value) {
    let env = ev.pointer("/params/envelope");
    let m = env.and_then(|e| e.get("dataMessage").or_else(|| e.pointer("/syncMessage/sentMessage")));
    let ids: Vec<&str> = m.and_then(|m| m.get("attachments")).and_then(Value::as_array).map(|a| a.iter().filter_map(|x| x.get("id").and_then(Value::as_str)).collect()).unwrap_or_default();
    for id in ids {
        let safe = !id.is_empty() && !id.starts_with('.') && id.chars().all(|c| c.is_ascii_alphanumeric() || "._-".contains(c));
        let path = dir.join(id);
        if !safe || path.exists() {
            continue;
        }
        let Ok(bearer) = session.bearer() else { return };
        let got = agent.get(&format!("{base}/attachment/{id}")).header("Authorization", &format!("Bearer {bearer}")).call();
        if let Ok(mut r) = got {
            if let Ok(bytes) = r.body_mut().with_config().limit(200 << 20).read_to_vec() {
                let _ = crate::paths::write_private(&path, &bytes);
            }
        }
    }
}
