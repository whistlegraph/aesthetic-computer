// sack.mjs — sacks: shareable directories a handle owns.
//
// Drop files into a sack; they are kept under your handle, never expire, and
// anyone with the sack's code can download them, one by one or as one zip.
//
// GET    ?code=X                 → { sack }                      (public)
// GET    ?code=X&file=ID[&inline=1] → 302 to the file              (public)
// GET    ?code=X&zip=1           → the whole sack as a .zip       (public)
// GET    [?only=X | ?trash=1]    → { handle, used, limit, fileLimit, sacks } (yours)
// POST   { action: "begin", code?, name?, files: [{ name, bytes, type }] }
//          → { code, partBytes, uploads: [{ id, name, parts: [url] }] }
// PUT    each part (partBytes long, the last one shorter) to its url, in order.
// POST   { action: "commit", code, ids: [ID] } → { sack, failed: [ID] }
// POST   { action: "rename", code, name }      → { sack }
// POST   { action: "trash", code }            → { code, trashed: true }
// POST   { action: "restore" | "purge", code, trashId } (from your Trash)
// DELETE ?code=X                 → move to Trash (older clients)
// DELETE ?code=X&file=ID         → remove one file permanently
//
// Storage: USER_SPACE_NAME bucket, key `<sub>/sack/<code>/<id>`, private ACL;
// Mongo: `sacks` { user, code, name, when, updated,
// files: [{ id, name, type, bytes, key, done, at, uploadId? }], nuked?, trashId?, purging? }

import { sampleWaveform } from "../../backend/sack-waveform.mjs";
import { randomBytes } from "node:crypto";
import { getSignedUrl } from "@aws-sdk/s3-request-presigner";
import {
  S3Client, GetObjectCommand, HeadObjectCommand, DeleteObjectsCommand,
  CreateMultipartUploadCommand, UploadPartCommand, ListPartsCommand,
  CompleteMultipartUploadCommand, AbortMultipartUploadCommand,
} from "@aws-sdk/client-s3";
import { authorize as authorizeUser, handleFor as handleForUser } from "../../backend/authorization.mjs";
import { connect } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";
import { generateUniqueCode } from "../../backend/generate-short-code.mjs";
import {
  SACKS, sackLimits, fileCounts, PART_BYTES, cleanName, parseDrop, partCount, sackBytes,
  showsInline, ownerStorage, zipStream,
} from "../../backend/sack.mjs";

const UPLOAD_SECONDS = 12 * 60 * 60;
const READ_SECONDS = 60 * 60;
const CORS = { "Access-Control-Allow-Methods": "GET, POST, DELETE, OPTIONS" };
const reply = (status, body) => respond(status, body, { ...CORS, "Cache-Control": "no-store" });

let s3;
function storage() {
  const accessKeyId = process.env.ART_KEY || process.env.DO_SPACES_KEY;
  const secretAccessKey = process.env.ART_SECRET || process.env.DO_SPACES_SECRET;
  if (!accessKeyId || !secretAccessKey) return null;
  s3 ||= new S3Client({
    endpoint: "https://" + (process.env.USER_ENDPOINT || "sfo3.digitaloceanspaces.com"),
    region: "us-east-1",
    credentials: { accessKeyId, secretAccessKey },
    requestChecksumCalculation: "WHEN_REQUIRED", // or a presigned PUT fails its checksum
  });
  const Bucket = process.env.USER_SPACE_NAME || "user-aesthetic-computer";
  const send = (Command, input) => s3.send(new Command({ Bucket, ...input }));
  return {
    begin: async (Key, ContentType) =>
      (await send(CreateMultipartUploadCommand, { Key, ContentType, ACL: "private" })).UploadId,
    partUrl: (Key, UploadId, PartNumber) =>
      getSignedUrl(s3, new UploadPartCommand({ Bucket, Key, UploadId, PartNumber }), { expiresIn: UPLOAD_SECONDS }),
    // Finish an upload from the parts storage itself holds, so the browser
    // never has to read an ETag back across origins.
    complete: async (Key, UploadId) => {
      try {
        const Parts = [];
        let PartNumberMarker;
        do {
          const page = await send(ListPartsCommand, { Key, UploadId, PartNumberMarker });
          for (const part of page.Parts || []) Parts.push({ ETag: part.ETag, PartNumber: part.PartNumber });
          PartNumberMarker = page.IsTruncated ? page.NextPartNumberMarker : undefined;
        } while (PartNumberMarker);
        if (!Parts.length) throw new Error("nothing uploaded");
        await send(CompleteMultipartUploadCommand, { Key, UploadId, MultipartUpload: { Parts } });
      } catch (error) {
        // A concurrent or retried commit may already have completed this exact key.
        if (error.name !== "NoSuchUpload") throw error;
      }
      return (await send(HeadObjectCommand, { Key })).ContentLength;
    },
    abort: (Key, UploadId, strict = false) => send(AbortMultipartUploadCommand, { Key, UploadId }).catch(error => {
      if (strict && error.name !== "NoSuchUpload") throw error;
    }),
    async remove(keys) {
      // A sack can span many drops. A successful batch can still have failed keys.
      for (let i = 0; i < keys.length; i += 1000) {
        const Objects = keys.slice(i, i + 1000).map(Key => ({ Key }));
        const result = await send(DeleteObjectsCommand, { Delete: { Objects, Quiet: true } });
        if (result.Errors?.length) throw new Error("Storage could not delete every file.");
      }
    },
    readUrl: (Key, name, inline) => getSignedUrl(s3, new GetObjectCommand({
      Bucket, Key,
      ResponseContentDisposition: `${inline ? "inline" : "attachment"}; filename="${name.replace(/[^\x20-\x7e]|["\\]/g, "_")}"; filename*=UTF-8''${encodeURIComponent(name)}`,
    }), { expiresIn: READ_SECONDS }),
    range: async (Key, first, last) => Buffer.from(await (await send(GetObjectCommand, {
      Key, Range: `bytes=${first}-${last}`,
    })).Body.transformToByteArray()),
    read: async (Key) => (await send(GetObjectCommand, { Key })).Body,
    // One object, or one byte range of it, as a web stream: what /media/sack serves.
    open: async (Key, Range) => {
      const got = await send(GetObjectCommand, { Key, ...(Range ? { Range } : {}) });
      return { body: got.Body.transformToWebStream(), length: got.ContentLength, range: got.ContentRange };
    },
  };
}

const fileId = () => randomBytes(6).toString("hex");

// What anyone holding the code may see.
// A file's own address on aesthetic.computer: short, same-origin, named.
export const mediaPath = (code, file) =>
  `/media/sack/${encodeURIComponent(code)}/${encodeURIComponent(file.id)}/${encodeURIComponent(file.name)}`;

function present(sack, handle) {
  const link = `/api/sack?code=${encodeURIComponent(sack.code)}`;
  const files = (sack.files || []).filter((file) => file.done).map((file) => ({
    id: file.id, name: file.name, type: file.type, bytes: file.bytes,
    ...(/\.wav$/i.test(file.name) ? { waveform: file.peaks ?? `${link}&file=${file.id}&waveform=1` } : {}),
    download: `${mediaPath(sack.code, file)}?download=1`,
    ...(showsInline(file.type) ? { inline: mediaPath(sack.code, file) } : {}),
  }));
  return {
    code: sack.code, name: sack.name, handle, when: sack.when, updated: sack.updated,
    bytes: files.reduce((sum, file) => sum + file.bytes, 0), files, zip: `${link}&zip=1`,
  };
}

export function createHandler({
  connectDatabase = connect, openStorage = storage,
  authorize = authorizeUser, handleFor = handleForUser, newCode = generateUniqueCode,
} = {}) {
  const handleOf = async (sub) => {
    const handle = await handleFor(sub);
    return handle ? "@" + String(handle).replace(/^@/, "") : null;
  };

  async function begin(store, db, user, body, { fileLimit, limit }) {
    const sacks = db.collection(SACKS);
    let sack = null;
    if (body.code) {
      sack = await sacks.findOne({ user: user.sub, code: String(body.code), nuked: { $ne: true } });
      if (!sack) return reply(404, { error: "No such sack of yours." });
    }
    let drop;
    try { drop = parseDrop(body.files, new Set((sack?.files || []).map((file) => file.name)), fileLimit); }
    catch (error) { return reply(400, { error: error.message }); }

    const adding = drop.reduce((sum, file) => sum + file.bytes, 0);
    const { bytes: used } = await ownerStorage(db, user.sub);
    if (used + adding > limit)
      return reply(413, { error: "That is more than your sack space has left.", used, limit, adding });

    const now = new Date();
    if (!sack) {
      sack = { user: user.sub, code: await newCode(sacks, { type: "sack" }),
        name: cleanName(body.name || drop[0].name).slice(0, 80), when: now, files: [] };
      await sacks.insertOne({ ...sack, updated: now });
    }
    const files = [], uploads = [];
    const owner = { user: user.sub, code: sack.code };
    const release = async () => {
      await Promise.all(files.map(file => store.abort(file.key, file.uploadId)));
      await sacks.updateOne(owner, { $pull: { files: { id: { $in: files.map(file => file.id) } } } });
    };
    try {
      for (const file of drop) {
        const id = fileId(), key = `${user.sub}/sack/${sack.code}/${id}`;
        const uploadId = await store.begin(key, file.type);
        files.push({ id, ...file, key, uploadId, done: false, at: now });
        const parts = [];
        for (let n = 1; n <= partCount(file.bytes); n++) parts.push(await store.partUrl(key, uploadId, n));
        uploads.push({ id, name: file.name, parts });
      }
      const reserved = await sacks.updateOne({ ...owner, nuked: { $ne: true } },
        { $push: { files: { $each: files } }, $set: { updated: now } });
      if (!reserved.matchedCount) throw new Error("Sack was removed during upload setup.");
      // Concurrent drops can both pass the first check. Count our reservation
      // before handing out its URLs, and release only this drop if it lost.
      const total = (await ownerStorage(db, user.sub)).bytes;
      if (total > limit) {
        await release();
        return reply(413, { error: "That is more than your sack space has left.", used: total - adding, limit, adding });
      }
    } catch (error) {
      await release();
      throw error;
    }
    return reply(200, { code: sack.code, partBytes: PART_BYTES, uploads });
  }

  async function commit(store, db, user, body, { fileLimit, limit }) {
    const sacks = db.collection(SACKS);
    const sack = await sacks.findOne({ user: user.sub, code: String(body.code || ""), nuked: { $ne: true } });
    if (!sack) return reply(404, { error: "No such sack of yours." });
    const ids = new Set(Array.isArray(body.ids) ? body.ids.map(String) : []);
    const failed = [];
    let { bytes: used } = await ownerStorage(db, user.sub);
    for (const file of sack.files) {
      if (file.done || !ids.has(file.id)) continue;
      const reserved = fileCounts(file) ? file.bytes : 0;
      let bytes;
      try {
        bytes = await store.complete(file.key, file.uploadId);
        // A completed file must fit its own live reservation as well as the
        // current grant. Independent commits cannot spend the same free bytes.
        if (bytes > reserved || bytes > fileLimit || used - reserved + bytes > limit) {
          await store.remove([file.key]);
          throw new Error("over the limit");
        }
      } catch (error) {
        console.warn("[sack] commit failed:", sack.code, file.id, error.message);
        await store.abort(file.key, file.uploadId);
        await sacks.updateOne({ _id: sack._id }, { $pull: { files: { uploadId: file.uploadId } } });
        used -= reserved;
        failed.push(file.id);
        continue;
      }
      const done = { ...file, bytes, done: true, at: new Date() };
      delete done.uploadId;
      const keep = { _id: sack._id, purging: { $ne: true } };
      const saved = await sacks.updateOne({ ...keep, "files.uploadId": file.uploadId },
        { $set: { "files.$": done, updated: done.at } });
      if (!saved.matchedCount) {
        // A second commit can finish just before the owner moves the sack to Trash.
        const kept = await sacks.findOne({ ...keep, "files.id": file.id });
        if (!kept) await store.remove([file.key]);
      }
      used += bytes - reserved;
    }
    const latest = await sacks.findOne({ _id: sack._id, nuked: { $ne: true } });
    if (!latest) return reply(404, { error: "No such sack of yours." });
    return reply(200, { sack: present(latest, await handleOf(user.sub)), failed });
  }

  async function rename(db, user, body) {
    const sacks = db.collection(SACKS);
    const name = cleanName(body.name).slice(0, 80);
    const sack = await sacks.findOneAndUpdate(
      { user: user.sub, code: String(body.code || ""), nuked: { $ne: true } },
      { $set: { name, updated: new Date() } }, { returnDocument: "after" });
    if (!sack) return reply(404, { error: "No such sack of yours." });
    return reply(200, { sack: present(sack, await handleOf(user.sub)) });
  }

  async function trash(db, user, code) {
    if (typeof code !== "string" || !code) return reply(400, { error: "Choose a sack." });
    // Keep the existing public read gate. Only this particular trip to Trash
    // carries a trashId, so a stale tab cannot purge a later deletion.
    const moved = await db.collection(SACKS).updateOne(
      { user: user.sub, code, nuked: { $ne: true } },
      { $set: { nuked: true, trashId: fileId(), updated: new Date() } });
    if (!moved.matchedCount) return reply(404, { error: "No such sack of yours." });
    return reply(200, { code, deleted: true, trashed: true });
  }

  async function fromTrash(store, db, user, { action, code, trashId }) {
    if (typeof code !== "string" || !code || typeof trashId !== "string" || !trashId)
      return reply(400, { error: "Choose a sack from Trash." });
    const sacks = db.collection(SACKS);
    const match = { user: user.sub, code, nuked: true, trashId };
    const missing = () => reply(404, { error: "That sack is no longer available in Trash." });
    if (action === "restore") {
      const restored = await sacks.updateOne({ ...match, purging: { $ne: true } },
        { $unset: { nuked: "", trashId: "" }, $set: { updated: new Date() } });
      return restored.matchedCount ? reply(200, { code, restored: true }) : missing();
    }

    // Claim the sack before touching storage. After a partial failure the
    // owner can retry, but can never restore a sack with missing objects.
    const sack = await sacks.findOneAndUpdate(match, { $set: { purging: true } }, { returnDocument: "after" });
    if (!sack) return missing();
    try {
      for (const file of sack.files) if (file.uploadId) await store.abort(file.key, file.uploadId, true);
      await store.remove(sack.files.map(file => file.key));
    } catch {
      return reply(503, { error: "Deletion incomplete. Retry in Trash." });
    }
    await sacks.updateOne(match, {
      $set: { files: [], updated: new Date() }, $unset: { name: "", trashId: "", purging: "" },
    });
    return reply(200, { code, purged: true });
  }

  async function removeFile(store, db, user, params) {
    const sacks = db.collection(SACKS);
    const sack = await sacks.findOne({ user: user.sub, code: String(params.code || ""), nuked: { $ne: true } });
    if (!sack) return reply(404, { error: "No such sack of yours." });
    const file = sack.files.find(file => file.id === params.file);
    if (!file) return reply(404, { error: "No such file in this sack." });
    if (file.uploadId) await store.abort(file.key, file.uploadId, true);
    await store.remove([file.key]);
    // A concurrent move to Trash must not retain a reference to a removed file.
    const updated = await sacks.findOneAndUpdate({ _id: sack._id },
      { $pull: { files: { id: params.file } }, $set: { updated: new Date() } }, { returnDocument: "after" });
    if (!updated || updated.nuked) return reply(404, { error: "No such sack of yours." });
    return reply(200, { sack: present(updated, await handleOf(user.sub)) });
  }

  // Stream a file from storage through aesthetic.computer, one Range at a time so
  // video can seek. Only pictures, audio and video show in the page; anything
  // else is a sandboxed download, so an uploaded page never runs on this origin.
  async function serve(store, file, inline, range) {
    const one = /^bytes=\d*-\d*$/.test(range || "") ? range : undefined;
    let got;
    try { got = await store.open(file.key, one); }
    catch (error) {
      if (error?.$metadata?.httpStatusCode === 416 || error?.name === "InvalidRange")
        return { statusCode: 416, body: "", headers: { "Content-Range": `bytes */${file.bytes}` } };
      throw error;
    }
    const name = file.name.replace(/[^\x20-\x7e]|["\\]/g, "_");
    return { statusCode: one && got.range ? 206 : 200, body: got.body, headers: {
      "Access-Control-Allow-Origin": "*",
      "Content-Type": inline ? file.type : "application/octet-stream",
      "Content-Length": String(got.length),
      ...(one && got.range ? { "Content-Range": got.range } : {}),
      "Accept-Ranges": "bytes",
      "Content-Disposition": `${inline ? "inline" : "attachment"}; filename="${name}"; filename*=UTF-8''${encodeURIComponent(file.name)}`,
      "X-Content-Type-Options": "nosniff",
      ...(inline ? {} : { "Content-Security-Policy": "sandbox; default-src 'none'" }),
      "Cache-Control": "private, no-store",
    } };
  }

  // Everything reachable by code alone.
  async function open(store, db, params, headers = {}) {
    const sack = await db.collection(SACKS).findOne({ code: String(params.code), nuked: { $ne: true } });
    if (!sack) return reply(404, { error: "No such sack." });
    const done = sack.files.filter((file) => file.done);
    if (params.file) {
      const file = done.find((each) => each.id === params.file);
      if (!file) return reply(404, { error: "No such file in this sack." });
      if (params.waveform === "1" && /\.wav$/i.test(file.name)) {
        if (file.peaks) return reply(200, { peaks: file.peaks });
        const peaks = await sampleWaveform(file.bytes, (first, last) => store.range(file.key, first, last));
        await db.collection(SACKS).updateOne({ _id: sack._id, "files.id": file.id },
          { $set: { "files.$.peaks": peaks } });
        return reply(200, { peaks });
      }
      const inline = params.download !== "1" && (params.stream === "1" || params.inline === "1") && showsInline(file.type);
      // Old ?file= links move to the file's /media/sack address.
      if (params.stream !== "1") return { statusCode: 302, body: "", headers: { ...CORS, "Access-Control-Allow-Origin": "*",
        "Cache-Control": "no-store", Location: mediaPath(sack.code, file) + (inline ? "" : "?download=1") } };
      return serve(store, file, inline, headers.range || headers.Range);
    }
    if (params.zip === "1") {
      if (!done.length) return reply(404, { error: "This sack is empty." });
      const name = `${sack.name.replace(/\.[a-z0-9]{1,5}$/i, "")}-${sack.code}.zip`;
      // An S3 body is already an async iterable of Buffers.
      const entries = done.map((file) => ({ name: file.name, bytes: file.bytes,
        open: async function* () { yield* await store.read(file.key); } }));
      return { statusCode: 200, body: ReadableStream.from(zipStream(entries)), headers: {
        ...CORS, "Access-Control-Allow-Origin": "*", "Cache-Control": "no-store", "Content-Type": "application/zip",
        "Content-Disposition": `attachment; filename="${name.replace(/[^\x20-\x7e]|["\\]/g, "_")}"; filename*=UTF-8''${encodeURIComponent(name)}`,
      } };
    }
    return reply(200, { sack: present(sack, await handleOf(sack.user)) });
  }

  return async function handler(event) {
    if (event.httpMethod === "OPTIONS") return reply(204, "");
    if (!["GET", "POST", "DELETE"].includes(event.httpMethod)) return reply(405, { error: "Method not allowed." });
    const store = openStorage();
    if (!store) return reply(503, { error: "Sack storage is not configured." });
    const params = event.queryStringParameters || {};

    let database;
    try {
      database = await connectDatabase();
      const db = database.db;
      if (event.httpMethod === "GET" && params.code && params.trash === undefined)
        return await open(store, db, params, event.headers || {});

      const user = await authorize(event.headers);
      if (!user?.sub) return reply(401, { error: "Log in to keep a sack." });
      const handle = await handleOf(user.sub);
      if (!handle) return reply(403, { error: "Sacks belong to handles. Claim one first." });

      if (event.httpMethod === "GET") {
        const inTrash = params.trash === "1";
        const match = inTrash ? { nuked: true, trashId: { $exists: true } } : { nuked: { $ne: true } };
        if (params.only !== undefined) match.code = String(params.only);
        const sacks = await db.collection(SACKS).find({ user: user.sub, ...match })
          .sort({ updated: -1 }).limit(500).toArray();
        const { bytes: used } = await ownerStorage(db, user.sub);
        return reply(200, { handle, used, ...await sackLimits(db, user.sub), sacks: sacks.map((sack) => ({
          code: sack.code, name: sack.name, when: sack.when, updated: sack.updated,
          ...(inTrash && { trashId: sack.trashId, purging: !!sack.purging }),
          bytes: sackBytes(sack), files: sack.files.filter((file) => file.done).length })) });
      }
      if (event.httpMethod === "DELETE") return params.file === undefined
        ? await trash(db, user, params.code) : await removeFile(store, db, user, params);

      let body;
      try { body = JSON.parse(event.body || "{}") || {}; }
      catch { return reply(400, { error: "Body must be JSON." }); }
      if (body.action === "begin") {
        await db.collection(SACKS).createIndex({ code: 1 }, { unique: true });
        await db.collection(SACKS).createIndex({ user: 1, updated: -1 });
        return await begin(store, db, user, body, await sackLimits(db, user.sub));
      }
      if (body.action === "commit") return await commit(store, db, user, body, await sackLimits(db, user.sub));
      if (body.action === "rename") return await rename(db, user, body);
      if (body.action === "trash") return await trash(db, user, body.code);
      if (body.action === "restore" || body.action === "purge") return await fromTrash(store, db, user, body);
      return reply(400, { error: "Unknown sack action." });
    } catch (error) {
      console.error("[sack] error:", error);
      return reply(500, { error: "Sack is unavailable. Try again." });
    } finally {
      await database?.disconnect?.();
    }
  };
}

export const handler = createHandler();
