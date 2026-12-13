// aclogin.rs — an aesthetic.computer login, for the gate (../gate).
//
// The browser signs in at hi.aesthetic.computer (Auth0, with PKCE) and comes
// back to http://localhost:44233/callback, as Aesel's login does: it is the same
// aesthetic.computer app. The refresh token is kept in the keyring. The access
// token is kept in memory only, and renewed a minute before it runs out.

use base64::{engine::general_purpose::URL_SAFE_NO_PAD, Engine as _};
use serde_json::{json, Value};
use sha2::{Digest, Sha256};
use std::io::{Read, Write};
use std::net::{TcpListener, TcpStream};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Mutex;
use std::time::{Duration, Instant};

use crate::vault;

pub const AUTH: &str = "https://hi.aesthetic.computer";
pub const CLIENT_ID: &str = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt";
const PORT: u16 = 44233;
const REDIRECT: &str = "http://localhost:44233/callback";
const SERVICE: &str = "computer.aesthetic.ncc-circles.ac";
const LABEL: &str = "NCCd aesthetic.computer login";

// The words that mean: sign in again. The gate and the app look for them.
pub const ENDED: &str = "the aesthetic.computer login has ended; sign in again";

pub struct Session {
    inner: Mutex<Inner>,
}

struct Inner {
    access: String,
    until: Instant,
    refresh: String,
}

impl Session {
    fn new(refresh: String) -> Session {
        Session { inner: Mutex::new(Inner { access: String::new(), until: Instant::now(), refresh }) }
    }

    // A token for the gate, renewed when it has less than a minute left.
    pub fn bearer(&self) -> Result<String, String> {
        let mut s = self.inner.lock().map_err(|_| "the login is broken".to_string())?;
        if !s.access.is_empty() && Instant::now() + Duration::from_secs(60) < s.until {
            return Ok(s.access.clone());
        }
        let t = token(json!({ "grant_type": "refresh_token", "client_id": CLIENT_ID, "refresh_token": s.refresh }))?;
        adopt(&mut s, &t)?;
        Ok(s.access.clone())
    }

    // The gate refused the token: the next bearer() asks for a new one.
    pub fn stale(&self) {
        if let Ok(mut s) = self.inner.lock() {
            s.access.clear();
        }
    }
}

fn adopt(s: &mut Inner, t: &Value) -> Result<(), String> {
    s.access = t.get("access_token").and_then(Value::as_str).ok_or("aesthetic.computer gave no access token")?.to_string();
    s.until = Instant::now() + Duration::from_secs(t.get("expires_in").and_then(Value::as_u64).unwrap_or(3600));
    // Auth0 may rotate the refresh token: the new one is kept.
    if let Some(r) = t.get("refresh_token").and_then(Value::as_str) {
        if r != s.refresh {
            s.refresh = r.to_string();
            let _ = vault::secret_set(SERVICE, LABEL, r.as_bytes());
        }
    }
    Ok(())
}

fn token(body: Value) -> Result<Value, String> {
    let agent: ureq::Agent = ureq::Agent::config_builder().timeout_global(Some(Duration::from_secs(20))).build().into();
    match agent.post(&format!("{AUTH}/oauth/token")).header("Content-Type", "application/json").send(body.to_string()) {
        Ok(mut r) => serde_json::from_str(&r.body_mut().read_to_string().map_err(|e| e.to_string())?).map_err(|e| e.to_string()),
        Err(ureq::Error::StatusCode(400 | 401 | 403)) => Err(ENDED.into()),
        Err(ureq::Error::StatusCode(c)) => Err(format!("aesthetic.computer answered {c}")),
        Err(e) => Err(format!("aesthetic.computer did not answer ({e})")),
    }
}

// The kept login, if there is one. It is renewed on first use, not here, so a
// computer that starts offline still starts.
pub fn resume() -> Result<Option<Session>, String> {
    // A test aid: an access token in the environment, used as it is and never kept.
    if let Ok(t) = std::env::var("NCC_GATE_TOKEN") {
        let s = Session::new(String::new());
        if let Ok(mut inner) = s.inner.lock() {
            inner.access = t.trim().to_string();
            inner.until = Instant::now() + Duration::from_secs(3600);
        }
        return Ok(Some(s));
    }
    let Some(bytes) = vault::secret_get(SERVICE)? else { return Ok(None) };
    let refresh = String::from_utf8(bytes).map_err(|_| "the kept login is not text".to_string())?;
    Ok((!refresh.is_empty()).then(|| Session::new(refresh)))
}

pub fn forget() {
    let _ = vault::secret_forget(SERVICE);
}

// ─── signing in ─────────────────────────────────────────────────────────────

pub struct Pending {
    pub url: String,
    verifier: String,
    state: String,
    listener: TcpListener,
}

// Takes the callback's port and makes the address the browser opens.
pub fn begin() -> Result<Pending, String> {
    let listener = TcpListener::bind(("127.0.0.1", PORT))
        .map_err(|_| format!("port {PORT} is in use: finish or close the other aesthetic.computer login (Aesel's) and try again"))?;
    let verifier = URL_SAFE_NO_PAD.encode(vault::random_key());
    let challenge = URL_SAFE_NO_PAD.encode(Sha256::digest(verifier.as_bytes()));
    let state = URL_SAFE_NO_PAD.encode(&vault::random_key()[..16]);
    let url = format!(
        "{AUTH}/authorize?response_type=code&client_id={CLIENT_ID}&redirect_uri={}&scope={}&state={state}&code_challenge={challenge}&code_challenge_method=S256",
        encode(REDIRECT),
        encode("openid profile email offline_access"),
    );
    Ok(Pending { url, verifier, state, listener })
}

// Waits (five minutes at most) for the browser to come back, trades the code
// for tokens and keeps the refresh token. Runs on a thread of its own.
pub fn finish(p: Pending, cancel: &AtomicBool) -> Result<Session, String> {
    p.listener.set_nonblocking(true).map_err(|e| e.to_string())?;
    let deadline = Instant::now() + Duration::from_secs(300);
    let code = loop {
        if cancel.load(Ordering::Relaxed) {
            return Err("signing in was cancelled".into());
        }
        match p.listener.accept() {
            Ok((stream, _)) => {
                if let Some(code) = callback(stream, &p.state)? {
                    break code;
                }
            }
            Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                if Instant::now() > deadline {
                    return Err("the browser did not come back from aesthetic.computer".into());
                }
                std::thread::sleep(Duration::from_millis(150));
            }
            Err(e) => return Err(e.to_string()),
        }
    };
    let t = token(json!({
        "grant_type": "authorization_code",
        "client_id": CLIENT_ID,
        "code_verifier": p.verifier,
        "code": code,
        "redirect_uri": REDIRECT,
    }))?;
    let refresh = t.get("refresh_token").and_then(Value::as_str).ok_or("aesthetic.computer gave no refresh token")?.to_string();
    vault::secret_set(SERVICE, LABEL, refresh.as_bytes())?;
    let session = Session::new(refresh);
    {
        let mut inner = session.inner.lock().map_err(|_| "the login is broken".to_string())?;
        adopt(&mut inner, &t)?;
    }
    Ok(session)
}

// One request to the callback port: the code, or None for anything else.
fn callback(mut s: TcpStream, state: &str) -> Result<Option<String>, String> {
    let _ = s.set_nonblocking(false);
    let _ = s.set_read_timeout(Some(Duration::from_secs(5)));
    let mut buf = vec![0u8; 8192];
    let mut n = 0;
    while n < buf.len() {
        match s.read(&mut buf[n..]) {
            Ok(0) | Err(_) => break,
            Ok(k) => {
                n += k;
                if buf[..n].windows(4).any(|w| w == b"\r\n\r\n") {
                    break;
                }
            }
        }
    }
    let head = String::from_utf8_lossy(&buf[..n]);
    let target = head.lines().next().and_then(|l| l.split(' ').nth(1)).unwrap_or("");
    let (path, query) = target.split_once('?').unwrap_or((target, ""));
    if path != "/callback" {
        answer(&mut s, 404, "Not here.");
        return Ok(None);
    }
    let get = |k: &str| query.split('&').find_map(|kv| kv.split_once('=').filter(|(a, _)| *a == k).map(|(_, v)| decode(v)));
    if let Some(err) = get("error") {
        let why = get("error_description").unwrap_or(err);
        answer(&mut s, 400, &format!("Not signed in: {why}"));
        return Err(format!("aesthetic.computer did not sign in ({why})"));
    }
    if get("state").as_deref() != Some(state) {
        answer(&mut s, 400, "This sign-in is not the one NCCd started.");
        return Ok(None);
    }
    let Some(code) = get("code") else {
        answer(&mut s, 400, "No code came back.");
        return Ok(None);
    };
    answer(&mut s, 200, "NCCd is signed in. You can close this tab.");
    Ok(Some(code))
}

fn answer(s: &mut TcpStream, status: u16, words: &str) {
    let body = format!(
        // The shared aesthetic.computer sign-in card; the inline rule is what shows
        // when that sheet cannot be fetched.
        "<!doctype html><meta charset=utf-8><meta name=viewport content=\"width=device-width,initial-scale=1\"><title>NCCd</title><style>body{{font:16px ui-monospace,monospace;background:#0b3a4a;color:#e4fbef;padding:40px}}</style><link rel=stylesheet href=\"https://aesthetic.computer/auth0/page.css\"><body class=ac-page><main class=ac-card><p>{}</p></main></body>",
        words.replace('&', "&amp;").replace('<', "&lt;")
    );
    let _ = write!(s, "HTTP/1.1 {status} OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}", body.len());
}

fn encode(s: &str) -> String {
    s.bytes()
        .map(|b| match b {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' => (b as char).to_string(),
            _ => format!("%{b:02X}"),
        })
        .collect()
}

fn decode(s: &str) -> String {
    let b = s.as_bytes();
    let mut out = Vec::with_capacity(b.len());
    let mut i = 0;
    while i < b.len() {
        match b[i] {
            b'%' if i + 2 < b.len() => {
                match u8::from_str_radix(std::str::from_utf8(&b[i + 1..i + 3]).unwrap_or("zz"), 16) {
                    Ok(v) => {
                        out.push(v);
                        i += 3;
                    }
                    Err(_) => {
                        out.push(b'%');
                        i += 1;
                    }
                }
            }
            b'+' => {
                out.push(b' ');
                i += 1;
            }
            c => {
                out.push(c);
                i += 1;
            }
        }
    }
    String::from_utf8_lossy(&out).into_owned()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn addresses_are_encoded_and_decoded() {
        assert_eq!(encode("http://localhost:44233/callback"), "http%3A%2F%2Flocalhost%3A44233%2Fcallback");
        assert_eq!(decode("a%20b+c%2Fd"), "a b c/d");
        assert_eq!(decode("100%"), "100%");
        assert_eq!(decode("%zz"), "%zz");
    }

    #[test]
    fn the_callback_gives_the_code_only_with_the_right_state() {
        let l = TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        let ask = |path: &str| {
            let path = path.to_string();
            std::thread::spawn(move || {
                let mut c = TcpStream::connect(("127.0.0.1", port)).unwrap();
                write!(c, "GET {path} HTTP/1.1\r\nHost: x\r\n\r\n").unwrap();
                let mut out = String::new();
                let _ = c.read_to_string(&mut out);
                out
            })
        };
        let t = ask("/callback?code=abc&state=s1");
        assert_eq!(callback(l.accept().unwrap().0, "s1").unwrap(), Some("abc".into()));
        assert!(t.join().unwrap().contains("signed in"));
        let t = ask("/callback?code=abc&state=other");
        assert_eq!(callback(l.accept().unwrap().0, "s1").unwrap(), None);
        t.join().unwrap();
        let t = ask("/favicon.ico");
        assert_eq!(callback(l.accept().unwrap().0, "s1").unwrap(), None);
        t.join().unwrap();
        let t = ask("/callback?error=access_denied&error_description=no%20thanks&state=s1");
        assert!(callback(l.accept().unwrap().0, "s1").is_err());
        t.join().unwrap();
    }
}
