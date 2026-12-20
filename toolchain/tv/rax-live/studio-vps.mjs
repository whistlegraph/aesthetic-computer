// Stage only the selected camera and its relay. Keep the DigitalOcean
// account, YouTube grant and channel credentials out of every archive.
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { studioSession } from "./studio.mjs";

const exec = promisify(execFile);
const station = "toolchain/tv/rax-live/";
const spectator = ["spectator-state", "spectator-models", "spectator-scene",
  "guest-eye", "bowl-surface", "flagstones", "skate-bowl", "wasm/project"]
  .map(file => "rax/" + file + ".mjs");
const native = [...spectator, "rax/wasm/project.wasm", "rax/film/camera.mjs",
  ...["station", "camera", "soundtrack", "live-shot"].map(file => station + file + ".mjs")];
const chat = ["studio-listeners.mjs", "live-chat.mjs", "live-voice.mjs"];
const python = "~/rax-live/" + station + ".venv/bin/python -B";
export const vpsRequirements = `command -v ffmpeg >/dev/null &&
  ffmpeg -hide_banner -muxers 2>/dev/null | grep -E '^[ ]*E[ ]+matroska[ ]' >/dev/null &&
  ffmpeg -hide_banner -encoders 2>/dev/null | grep -E '[ ]libx264[ ]' >/dev/null &&
  ffmpeg -hide_banner -filters 2>/dev/null | grep -E '[ ]drawtext[ ]' >/dev/null &&
  command -v systemd-run >/dev/null &&
  systemctl --user show --property=Version >/dev/null &&
  node -e 'const f = require("node:fs").lstatSync(require("node:os").homedir()+"/.config/rax-live/eye.pem");
    if (!f.isFile() || (f.mode & 0o077) || typeof WebSocket !== "function") process.exit(1)'`;

export async function studioArchive({vps = false, rehearsal = false, readers = false} = {}) {
  const args = ["cf", "-", "studio.py", "relay.py", "simulcast.py"];
  if (readers) args.push(...chat);
  if (rehearsal) args.push("studio-rehearse.py");
  if (vps || rehearsal) args.push("-C", "../../..", ...native);
  const {stdout} = await exec("tar", args, {cwd:import.meta.dirname, encoding:"buffer",
    maxBuffer:2 ** 20, timeout:8000});
  return stdout;
}

function cameraService(seconds, id) {
  const session = studioSession(id);
  const options = session ? "--unit=rax-studio-" + id + " --setenv=RAX_TV_ON_RELAY=1" : "--wait --pipe";
  const pipeline = session ? "studio | " + python + " studio.py live --dual" :
    "render | " + python + " studio-rehearse.py";
  return `systemd-run --user --quiet --collect --service-type=exec ${options} \\
      --working-directory="$PWD" --property=RuntimeMaxSec=${seconds}s \\
      --property=TimeoutStopSec=8s --property=UMask=0077 --setenv=PATH \\
      /bin/bash -eo pipefail -c 'node ${station}station.mjs ${pipeline}'`;
}

// The temporary check has no path to a live relay. Even an interrupted
// terminal leaves no persistent show or service on the VPS.
export async function privateCheck(remote, {rehearsal = false, vps = false, skip = false} = {}) {
  const archive = await studioArchive({rehearsal});
  const task = rehearsal
    ? cameraService(40)
    : (vps ? vpsRequirements + " && " : "") + "touch saved-inputs" + (skip ? " no-youtube" : "") +
      " && " + python + " studio.py check";
  return remote(`set -euo pipefail
    umask 077
    work=$(mktemp -d)
    trap 'rm -rf -- "$work"' EXIT
    cd "$work"
    tar xf -
    ${task}`, archive, rehearsal ? 55000 : 15000);
}

export function startVps(show) {
  const {directory} = studioSession(show.session);
  const seconds = Math.floor((show.until - Date.now()) / 1000);
  if (!show.saved || show.mode !== "vps" || !Number.isSafeInteger(seconds) ||
      seconds < 1 || seconds > 7200) throw Error("Invalid VPS show");
  return `set -eu
    cd ${directory}
    test -f saved-inputs && test -f tiktok.go && test ! -e stop || exit 1
    exec ${cameraService(seconds,show.session)}`;
}

export function stopVps(id) {
  if (!studioSession(id)) throw Error("Missing VPS show");
  const unit = "rax-studio-" + id + ".service";
  return `systemctl --user stop ${unit} >/dev/null 2>&1 || :
    state=$(systemctl --user show --property=ActiveState --value ${unit}) || exit 1
    case "$state" in inactive|failed) exit 0 ;; *) exit 1 ;; esac`;
}
