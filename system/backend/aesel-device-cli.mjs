#!/usr/bin/env node
// Run on lith, by a maintainer who can already SSH there (`ac-deploy device`):
// the root of trust for Aesel release keys, used when no machine or passkey is
// enrolled yet to approve the first one.
//
//   node --env-file=.env backend/aesel-device-cli.mjs approve CODE
//   node --env-file=.env backend/aesel-device-cli.mjs passkey      a one-time link that adds a passkey
//   node --env-file=.env backend/aesel-device-cli.mjs list
import { connect, closePool } from "./database.mjs";
import { PENDING_MS, hashTicket, randomCode } from "./aesel-device.mjs";

const [word, value] = process.argv.slice(2);
const owner = process.env.ADMIN_SUB;
if (!owner) { console.error("ADMIN_SUB is not set."); process.exit(1); }
const { db } = await connect();
let status = 0;
try {
  const devices = db.collection("aesel-devices"), now = new Date();
  if (word === "approve" && /^[A-Za-z0-9_-]{22,64}$/.test(value || "")) {
    const done = await devices.findOneAndUpdate({ code: value, owner, state: "pending", expiresAt: { $gt: now } },
      { $set: { state: "enrolled", enrolledAt: now, approvedBy: "lith" }, $unset: { code: "", challenge: "", expiresAt: "" } }, { returnDocument: "after" });
    if (done) console.log(`enrolled ${done.label} (device ${done._id.slice(0, 12)})`);
    else { console.error("Nothing is waiting under this code. Ask the machine again: aesel device"); status = 1; }
  } else if (word === "passkey") {
    const tickets = db.collection("aesel-key-tickets"), ticket = randomCode(24);
    await tickets.createIndex({ expiresAt: 1 }, { expireAfterSeconds: 0 });
    await tickets.insertOne({ _id: hashTicket(ticket), owner, expiresAt: new Date(now.getTime() + PENDING_MS) });
    console.log(`https://aesthetic.computer/aesel/key.html#passkey=${ticket}`);
  } else if (word === "list") {
    for (const device of await devices.find({ owner }, { projection: { publicKey: 0, code: 0, challenge: 0 } }).toArray())
      console.log(`machine  ${device._id.slice(0, 12)}  ${device.state.padEnd(8)}  ${device.label}  by ${device.approvedBy || "-"}`);
    for (const passkey of await db.collection("aesel-passkeys").find({ owner }, { projection: { publicKey: 0 } }).toArray())
      console.log(`passkey  ${passkey._id.slice(0, 12)}            ${passkey.label}`);
  } else { console.error("usage: aesel-device-cli.mjs approve CODE | passkey | list"); status = 2; }
} finally { await closePool?.(); }
process.exit(status);
