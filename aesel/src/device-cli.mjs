// `aesel device …` — enroll this machine to release, and manage the others.
// What each word does is at the top of device-key.mjs.
import { ACSession } from "./ac-session.mjs";
import { codeFrom, deviceClient, ensureDevice, forgetDevice, loadDevice } from "./device-key.mjs";
import { qrBlock } from "./qr.mjs";

const USAGE = "usage: aesel device [request | approve CODE | passkey | list | revoke ID | forget]";
const link = (url, out) => {
  try { out(qrBlock(url).lines.map((line) => "    " + line).join("\n")); } catch {}
  out("    " + url);
};
const when = (date) => (date ? String(date).slice(0, 10) : "");

export async function deviceCommand(args, { out = console.log, session = new ACSession(), client = deviceClient({ session }), wait = (ms) => new Promise((done) => setTimeout(done, ms)), patience = 10 * 60_000 } = {}) {
  const [word, value] = args;
  if (args.length > 2 || (value !== undefined && !["approve", "revoke"].includes(word))) throw new Error(USAGE);
  // `request` asks and prints the link without waiting, for a caller that cannot sit on a command.
  if (word === undefined || word === "request") {
    const device = ensureDevice();
    const asked = await client.request();
    if (asked.state === "enrolled") return out(`${device.label} is enrolled to release (device ${device.id.slice(0, 12)}).`);
    const code = codeFrom(asked.url);
    out(`${device.label} is asking to release as @jeffrey (device ${device.id.slice(0, 12)}). Approve it one of three ways:`);
    out("  with a passkey, at this link:");
    link(asked.url, out);
    out(`  from a machine that is already enrolled:  aesel device approve ${code}`);
    out(`  from a maintainer checkout (the first machine):  ac-deploy device ${code}`);
    if (word === "request") return;
    out("Waiting up to ten minutes…");
    for (const until = Date.now() + patience; Date.now() < until; ) {
      await wait(3000);
      const { state } = await client.status();
      if (state === "enrolled") return out(`${device.label} is enrolled. Release its edits with: aesel deploy self "what changed"`);
      if (state !== "pending") throw new Error(state === "revoked" ? "This device key was revoked." : "Nobody approved in time. Run aesel device again.");
    }
    throw new Error("Nobody approved in time. Run aesel device again.");
  }
  if (word === "approve") {
    const code = codeFrom(value || "");
    if (!code) throw new Error("usage: aesel device approve CODE (the code the other machine printed)");
    return out(`Enrolled ${(await client.approve(code)).enrolled}.`);
  }
  if (word === "passkey") {
    const { url } = await client.passkey();
    out("Open this within ten minutes on the phone or computer that will hold the passkey (a YubiKey works the same way):");
    return link(url, out);
  }
  if (word === "list") {
    const { devices, passkeys } = await client.list(), here = loadDevice()?.id;
    if (!devices.length && !passkeys.length) return out("No machine is enrolled yet. Run: aesel device");
    for (const device of devices) out(`machine  ${device._id.slice(0, 12)}  ${device.state.padEnd(8)}  ${device.label}${device._id === here ? " (this one)" : ""}  ${when(device.enrolledAt)}  by ${device.approvedBy || "?"}`);
    for (const passkey of passkeys) out(`passkey  ${passkey._id.slice(0, 12)}  ${"".padEnd(8)}  ${passkey.label}  ${when(passkey.createdAt)}`);
    return;
  }
  if (word === "revoke") {
    if (!value) throw new Error("usage: aesel device revoke ID (from aesel device list)");
    return out(`Revoked ${(await client.revoke(value)).revoked}.`);
  }
  if (word === "forget") {
    const device = loadDevice();
    if (!device) return out("This machine has no release key.");
    forgetDevice();
    return out(`Deleted this machine's key (${device.id.slice(0, 12)}). Revoke it on the server too: aesel device revoke ${device.id.slice(0, 12)}`);
  }
  throw new Error(USAGE);
}
