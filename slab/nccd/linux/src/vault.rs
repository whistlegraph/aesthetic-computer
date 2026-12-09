// vault.rs — the two keys, and the seal on every line of the chat log.
//
// As on the Mac, NCCd keeps two random 32-byte keys: one seals the chat logs,
// one opens the Signal engine's store. On the Mac they are in the login
// Keychain; here they are in the Secret Service (GNOME Keyring, or oo7), under
// the same names. A copy of the files is not a copy of the chat.
//
// The seal is the Mac app's, byte for byte: "1:" + base64(nonce ‖ ciphertext ‖
// tag), AES-256-GCM, with the circle's group id bound in, so a line cannot be
// moved to another circle's log.

use aes_gcm::aead::{Aead, AeadCore, KeyInit, OsRng, Payload};
use aes_gcm::{Aes256Gcm, Key, Nonce};
use base64::engine::general_purpose::STANDARD as B64;
use base64::Engine as _;
use std::collections::HashMap;
use std::sync::OnceLock;

pub const LOG_SERVICE: &str = "computer.aesthetic.ncc-circles.log";
pub const ENGINE_SERVICE: &str = "computer.aesthetic.ncc-circles.engine";
const MARK: &str = "1:";

static LOG_KEY: OnceLock<Option<[u8; 32]>> = OnceLock::new();

// Set once, when the keyring has answered. None: the app keeps what arrives in
// memory and writes nothing.
pub fn set_log_key(key: Option<[u8; 32]>) {
    let _ = LOG_KEY.set(key);
}
pub fn log_key() -> Option<[u8; 32]> {
    LOG_KEY.get().copied().flatten()
}

pub fn random_key() -> [u8; 32] {
    let k = Aes256Gcm::generate_key(OsRng);
    let mut out = [0u8; 32];
    out.copy_from_slice(&k);
    out
}

pub fn seal_with(key: &[u8; 32], plain: &[u8], gid: &str) -> Option<String> {
    let cipher = Aes256Gcm::new(Key::<Aes256Gcm>::from_slice(key));
    let nonce = Aes256Gcm::generate_nonce(&mut OsRng);
    let sealed = cipher.encrypt(&nonce, Payload { msg: plain, aad: gid.as_bytes() }).ok()?;
    let mut all = nonce.to_vec();
    all.extend(sealed);
    Some(format!("{MARK}{}", B64.encode(all)))
}

pub fn open_with(key: &[u8; 32], line: &str, gid: &str) -> Option<Vec<u8>> {
    let all = B64.decode(line.strip_prefix(MARK)?).ok()?;
    if all.len() < 12 + 16 {
        return None;
    }
    let (nonce, sealed) = all.split_at(12);
    let cipher = Aes256Gcm::new(Key::<Aes256Gcm>::from_slice(key));
    cipher.decrypt(Nonce::from_slice(nonce), Payload { msg: sealed, aad: gid.as_bytes() }).ok()
}

pub fn seal(plain: &[u8], gid: &str) -> Option<String> {
    seal_with(&log_key()?, plain, gid)
}
pub fn open(line: &str, gid: &str) -> Option<Vec<u8>> {
    open_with(&log_key()?, line, gid)
}

// A test aid, as on the Mac: 64 hex characters in the environment, and the keyring is not asked.
fn from_env(var: &str) -> Option<[u8; 32]> {
    let text = std::env::var(var).ok()?;
    let bytes = hex::decode(text.trim()).ok()?;
    bytes.try_into().ok()
}

// The key under `service`, made on the first run. When the keyring refuses or
// is locked, no second key is ever made: the answer is an error.
pub fn keyring_key(service: &str, label: &str, env: &str) -> Result<[u8; 32], String> {
    if let Some(k) = from_env(env) {
        return Ok(k);
    }
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .map_err(|e| e.to_string())?;
    rt.block_on(async {
        let keyring = oo7::Keyring::new().await.map_err(|e| format!("the keyring did not open ({e})"))?;
        let _ = keyring.unlock().await;
        let attrs = HashMap::from([("application", "nccd"), ("service", service), ("account", "key")]);
        let items = keyring.search_items(&attrs).await.map_err(|e| format!("the keyring did not answer ({e})"))?;
        if let Some(item) = items.first() {
            let _ = item.unlock().await;
            let secret = item.secret().await.map_err(|e| format!("the keyring did not give the key ({e})"))?;
            let bytes: &[u8] = secret.as_ref();
            return bytes.try_into().map_err(|_| "the key in the keyring is not 32 bytes".to_string());
        }
        let fresh = random_key();
        keyring
            .create_item(label, &attrs, fresh.to_vec(), true)
            .await
            .map_err(|e| format!("the keyring did not keep a new key ({e})"))?;
        Ok(fresh)
    })
}

// A secret of any length under `service` (the aesthetic.computer login), for
// keeping, reading and forgetting. None when the keyring has none.
fn block_on<T>(work: impl std::future::Future<Output = Result<T, String>>) -> Result<T, String> {
    let rt = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .map_err(|e| e.to_string())?;
    rt.block_on(work)
}

async fn open_keyring() -> Result<oo7::Keyring, String> {
    let keyring = oo7::Keyring::new().await.map_err(|e| format!("the keyring did not open ({e})"))?;
    let _ = keyring.unlock().await;
    Ok(keyring)
}

pub fn secret_get(service: &str) -> Result<Option<Vec<u8>>, String> {
    block_on(async {
        let keyring = open_keyring().await?;
        let attrs = HashMap::from([("application", "nccd"), ("service", service), ("account", "key")]);
        let items = keyring.search_items(&attrs).await.map_err(|e| format!("the keyring did not answer ({e})"))?;
        let Some(item) = items.first() else { return Ok(None) };
        let _ = item.unlock().await;
        let secret = item.secret().await.map_err(|e| format!("the keyring did not give the secret ({e})"))?;
        let bytes: &[u8] = secret.as_ref();
        Ok(Some(bytes.to_vec()))
    })
}

pub fn secret_set(service: &str, label: &str, secret: &[u8]) -> Result<(), String> {
    block_on(async {
        let keyring = open_keyring().await?;
        let attrs = HashMap::from([("application", "nccd"), ("service", service), ("account", "key")]);
        keyring
            .create_item(label, &attrs, secret.to_vec(), true)
            .await
            .map_err(|e| format!("the keyring did not keep it ({e})"))
    })
}

pub fn secret_forget(service: &str) -> Result<(), String> {
    block_on(async {
        let keyring = open_keyring().await?;
        let attrs = HashMap::from([("application", "nccd"), ("service", service), ("account", "key")]);
        keyring.delete(&attrs).await.map_err(|e| format!("the keyring did not forget it ({e})"))
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_line_opens_only_in_its_own_circle() {
        let key = random_key();
        let line = seal_with(&key, b"{\"ts\":1}", "group-a").unwrap();
        assert!(line.starts_with("1:"));
        assert_eq!(open_with(&key, &line, "group-a").unwrap(), b"{\"ts\":1}");
        assert!(open_with(&key, &line, "group-b").is_none());
        assert!(open_with(&random_key(), &line, "group-a").is_none());
    }
}
