// engine.rs — the app's side of the Signal engine (../engine).
//
// The engine runs on a thread of its own. Requests go in as JSON lines; its
// replies and events come back as JSON lines through a C callback, on the
// engine's thread. The callback only puts the line on a channel; the app reads
// the channel on GTK's main loop, so every line is handled where the window is.

use serde_json::{json, Value};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::ffi::{c_char, c_void, CStr, CString};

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
}

impl Engine {
    pub fn running(&self) -> bool {
        self.ptr.get() != 0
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
