// paths.rs — where NCCd for Linux keeps its settings and its data.
//
// The config has the same file and the same shape as the Mac app's
// (~/.config/ncc-circles/config.json): this file ships in a public repo, so it
// carries no club data. Group ids and names are written to the config on the
// first run. The data folder follows XDG: ~/.local/share/ncc-circles.

use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};
use std::collections::HashMap;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};

pub fn home() -> PathBuf {
    std::env::var_os("HOME").map(PathBuf::from).unwrap_or_else(|| PathBuf::from("/"))
}

fn xdg(var: &str, fallback: &str) -> PathBuf {
    std::env::var_os(var).map(PathBuf::from).filter(|p| p.is_absolute()).unwrap_or_else(|| home().join(fallback))
}

fn env_path(var: &str) -> Option<PathBuf> {
    std::env::var_os(var).map(PathBuf::from).filter(|p| p.is_absolute())
}

pub fn root() -> PathBuf {
    env_path("NCC_CIRCLES_HOME").unwrap_or_else(|| xdg("XDG_DATA_HOME", ".local/share").join("ncc-circles"))
}
pub fn config_file() -> PathBuf {
    env_path("NCC_CIRCLES_CONFIG").unwrap_or_else(|| xdg("XDG_CONFIG_HOME", ".config").join("ncc-circles/config.json"))
}
pub fn log_dir() -> PathBuf {
    root().join("log")
}
pub fn engine_dir() -> PathBuf {
    root().join("engine")
}
pub fn attachments_dir() -> PathBuf {
    engine_dir().join("attachments")
}
pub fn account_file() -> PathBuf {
    engine_dir().join("account.json")
}
// There when Signal is a gate's (../gate): {"gate": "https://…/nccd"}.
pub fn gate_file() -> PathBuf {
    root().join("gate.json")
}
pub fn read_gate() -> Option<String> {
    let v: Value = serde_json::from_slice(&std::fs::read(gate_file()).ok()?).ok()?;
    v.get("gate")?.as_str().filter(|u| u.starts_with("https://")).map(str::to_string)
}
pub fn web_dir() -> PathBuf {
    root().join("web")
}
pub fn state_file() -> PathBuf {
    root().join("state.json")
}
pub fn cache_dir() -> PathBuf {
    xdg("XDG_CACHE_HOME", ".cache").join("ncc-circles")
}

pub fn expand(p: &str) -> PathBuf {
    match p.strip_prefix("~/") {
        Some(rest) => home().join(rest),
        None => PathBuf::from(p),
    }
}

// Only the owner reads it.
pub fn lock(p: &Path, dir: bool) {
    let _ = std::fs::set_permissions(p, std::fs::Permissions::from_mode(if dir { 0o700 } else { 0o600 }));
}

// The folders, made and closed to everyone but this account.
pub fn prepare() {
    for dir in [root(), log_dir(), engine_dir(), web_dir()] {
        let _ = std::fs::create_dir_all(&dir);
        lock(&dir, true);
    }
}

// A file written whole or not at all, that only the owner reads.
pub fn write_private(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    use std::io::Write;
    use std::os::unix::fs::OpenOptionsExt;
    if let Some(dir) = path.parent() {
        std::fs::create_dir_all(dir)?;
    }
    let temp = path.with_extension("new");
    let _ = std::fs::remove_file(&temp);
    let mut f = std::fs::OpenOptions::new().write(true).create_new(true).mode(0o600).open(&temp)?;
    f.write_all(bytes)?;
    f.sync_all()?;
    std::fs::rename(&temp, path)
}

#[derive(Serialize, Deserialize, Clone, Debug)]
#[serde(rename_all = "camelCase")]
pub struct CircleConf {
    pub group_id: String, // the group's id (base64), as signal-cli gives it
    pub name: String,     // the Signal group's own name
    pub title: String,    // the short name the rail shows
    pub kind: String,     // "circle" (a sociocracy circle) or "commons"
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub role_key: Option<String>,
}

fn default_match() -> Vec<String> {
    vec!["nela computer club".into(), "computer club".into(), "ncc".into()]
}

#[derive(Serialize, Deserialize, Clone, Debug)]
#[serde(rename_all = "camelCase")]
pub struct Config {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub people_ledger: Option<String>, // optional people.json (names, colours, roles)
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub wiki_url: Option<String>, // default: https://wiki.nela.computer
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub forge_url: Option<String>, // default: https://git.nela.computer
    #[serde(rename = "match", default = "default_match")]
    pub patterns: Vec<String>, // a Signal group whose name has one of these is the club's
    #[serde(default)]
    pub circles: Vec<CircleConf>,
    // What the Mac app keeps here (signal-cli paths and the like) stays as it is.
    #[serde(flatten)]
    pub other: Map<String, Value>,
}

impl Default for Config {
    fn default() -> Self {
        Config { people_ledger: None, wiki_url: None, forge_url: None, patterns: default_match(), circles: vec![], other: Map::new() }
    }
}

impl Config {
    pub fn load() -> Config {
        if let Some(conf) = std::fs::read(config_file()).ok().and_then(|d| serde_json::from_slice::<Config>(&d).ok()) {
            return conf;
        }
        let mut conf = Config::default();
        let vault = home().join("aesthetic-computer-vault/nela-computer-club/people/people.json");
        if vault.exists() {
            conf.people_ledger = Some("~/aesthetic-computer-vault/nela-computer-club/people/people.json".into());
        }
        conf.save();
        conf
    }

    pub fn save(&self) {
        if let Ok(text) = serde_json::to_vec_pretty(self) {
            let _ = write_private(&config_file(), &text);
        }
    }

    // The gate this person may use instead of a Signal link of this computer's
    // own (config "gate"); only an https address counts.
    pub fn gate(&self) -> Option<String> {
        self.other.get("gate")?.as_str().filter(|u| u.starts_with("https://")).map(|u| u.trim_end_matches('/').to_string())
    }

    // Whose the gate is ("@jeffrey"), for the login page (config "gateOwner").
    pub fn gate_owner(&self) -> Option<String> {
        self.other.get("gateOwner")?.as_str().filter(|o| !o.trim().is_empty()).map(|o| o.trim().to_string())
    }

    pub fn wiki(&self) -> String {
        self.wiki_url.clone().unwrap_or_else(|| "https://wiki.nela.computer".into()).trim_end_matches('/').to_string()
    }
    pub fn forge(&self) -> String {
        self.forge_url.clone().unwrap_or_else(|| "https://git.nela.computer".into()).trim_end_matches('/').to_string()
    }
}

// What the window remembers between launches (the Mac app's UserDefaults).
#[derive(Serialize, Deserialize, Clone, Debug)]
pub struct State {
    #[serde(default)]
    pub read: HashMap<String, i64>, // group id → the newest message read (unix ms)
    #[serde(default = "one")]
    pub zoom: f64,
    #[serde(default)]
    pub width: i32,
    #[serde(default)]
    pub height: i32,
}

fn one() -> f64 {
    1.0
}

impl Default for State {
    fn default() -> Self {
        State { read: HashMap::new(), zoom: 1.0, width: 0, height: 0 }
    }
}

impl State {
    pub fn load() -> State {
        std::fs::read(state_file()).ok().and_then(|d| serde_json::from_slice(&d).ok()).unwrap_or_default()
    }
    pub fn save(&self) {
        if let Ok(text) = serde_json::to_vec_pretty(self) {
            let _ = write_private(&state_file(), &text);
        }
    }
}
