import { spawn } from "node:child_process";

// Selected text can be private. Pass it only on stdin, never in argv or logs.
function pipeTo(command, args, text, env) {
  return new Promise(resolve => {
    const child = spawn(command, args, { env, stdio: ["pipe", "ignore", "ignore"], windowsHide: true, timeout: 5000 });
    child.on("error", () => resolve(false));
    child.stdin?.on("error", () => resolve(false));
    child.on("close", code => resolve(code === 0));
    child.stdin?.end(text);
  }).catch(() => false);
}

export async function writeClipboard(text, platform = process.platform, env = process.env) {
  if (platform === "darwin") return pipeTo("pbcopy", [], text, env);
  if (platform === "win32") return pipeTo("clip.exe", [], Buffer.from(text, "utf16le"), env);
  if (env.WAYLAND_DISPLAY && await pipeTo("wl-copy", [], text, env)) return true;
  if (await pipeTo("xclip", ["-selection", "clipboard"], text, env)) return true;
  return pipeTo("xsel", ["--clipboard", "--input"], text, env);
}
