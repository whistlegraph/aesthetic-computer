// updater.rs — new versions of NCCd for Linux.
//
// The Linux build has its own manifest, beside the Mac app's:
//   https://assets.aesthetic.computer/nccd/linux/latest.json
//   {"version", "rpm", "sha256", "bytes"}
// The app reads it at launch and every half hour. When a newer version is
// there, the rail says so; a press downloads the package, checks its size and
// its sha256 against the manifest, and asks the system to install it
// (pkexec dnf install, which asks for the password). Nothing is installed
// without that answer. Then the app starts again as the new version.

use serde::Deserialize;
use sha2::{Digest, Sha256};
use std::io::Read;
use std::path::PathBuf;

pub const MANIFEST: &str = "https://assets.aesthetic.computer/nccd/linux/latest.json";
pub const INSTALLED: &str = "/usr/bin/nccd";

#[derive(Deserialize, Clone, Debug)]
pub struct Update {
    pub version: String,
    pub rpm: String,
    pub sha256: String,
    pub bytes: u64,
}

pub fn this_version() -> &'static str {
    env!("CARGO_PKG_VERSION")
}

fn parts(v: &str) -> Vec<u64> {
    v.split('.').map(|p| p.parse().unwrap_or(0)).collect()
}

pub fn newer(theirs: &str, ours: &str) -> bool {
    parts(theirs) > parts(ours)
}

// Runs on a thread of its own.
pub fn check() -> Result<Option<Update>, String> {
    let url = std::env::var("NCCD_MANIFEST").unwrap_or_else(|_| MANIFEST.into());
    let mut res = ureq::get(&url).call().map_err(|e| e.to_string())?;
    let text = res.body_mut().read_to_string().map_err(|e| e.to_string())?;
    let u: Update = serde_json::from_str(&text).map_err(|e| e.to_string())?;
    if !u.rpm.starts_with("https://assets.aesthetic.computer/nccd/") || u.sha256.len() != 64 {
        return Err("the manifest does not look right".into());
    }
    Ok(newer(&u.version, this_version()).then_some(u))
}

// Downloads and checks the package. Runs on a thread of its own.
pub fn fetch(u: &Update) -> Result<PathBuf, String> {
    let dir = crate::paths::cache_dir();
    std::fs::create_dir_all(&dir).map_err(|e| e.to_string())?;
    let name = u.rpm.rsplit('/').next().filter(|n| n.ends_with(".rpm") && !n.contains("..")).ok_or("the package's name is not right")?;
    let path = dir.join(name);
    let res = ureq::get(&u.rpm).call().map_err(|e| e.to_string())?;
    let mut reader = res.into_body().into_reader();
    let mut bytes = Vec::new();
    reader.by_ref().take(u.bytes + 1).read_to_end(&mut bytes).map_err(|e| e.to_string())?;
    if bytes.len() as u64 != u.bytes {
        return Err("the download is not the size the manifest says".into());
    }
    if hex::encode(Sha256::digest(&bytes)) != u.sha256.to_lowercase() {
        return Err("the download's sha256 is not the manifest's".into());
    }
    std::fs::write(&path, &bytes).map_err(|e| e.to_string())?;
    Ok(path)
}

// Asks the system to install it. Runs on a thread of its own.
pub fn install(path: &PathBuf) -> Result<(), String> {
    let status = std::process::Command::new("pkexec")
        .args(["dnf", "install", "-y"])
        .arg(path)
        .stdin(std::process::Stdio::null())
        .status()
        .map_err(|e| e.to_string())?;
    if status.success() {
        Ok(())
    } else {
        Err("the install was refused or did not finish".into())
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn versions_compare_as_numbers() {
        assert!(super::newer("0.1.10", "0.1.9"));
        assert!(super::newer("0.2.0", "0.1.9"));
        assert!(!super::newer("0.1.0", "0.1.0"));
        assert!(!super::newer("0.0.9", "0.1.0"));
    }
}
