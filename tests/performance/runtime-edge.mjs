// Probe the public cache keys a module preload and a plain fetch can see.
// Never execute the returned scripts or connect to a Rax room.
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";

const ac = "https://aesthetic.computer";
const rax = "https://rax.ac";
const clock = "https://laklok.com";
const manifest = "aesthetic.computer/lib/disk-worker-manifest.json";
const sha = (bytes) => createHash("sha256").update(bytes).digest("hex");

function committed(revision, path) {
  return execFileSync("git", ["show", revision + ":" + path], {
    cwd: new URL("../../", import.meta.url),
    maxBuffer: 32 << 20,
  });
}

async function servedRevision(request, site) {
  const response = await request(site + "/", {
    signal: AbortSignal.timeout(20000),
  });
  await response.body?.cancel();
  const revision = response.headers.get("x-ac-commit");
  if (!response.ok || !/^[0-9a-f]{40}$/.test(revision)) {
    throw Error("Could not identify the deployed AC revision");
  }
  return revision;
}

export async function checkEdge(request = fetch, read = committed, { laklok = false } = {}) {
  const site = laklok ? clock : ac;
  const revision = await servedRevision(request, site);
  const { filename } = JSON.parse(read(revision, "system/public/" + manifest));
  if (!/^disk\.worker\.[a-f0-9]{12}\.mjs$/.test(filename))
    throw Error("Invalid worker filename");
  const paths = [
    [site, "sw.js"],
    [site, "aesthetic.computer/boot.mjs"],
    [site, "aesthetic.computer/bios.mjs"],
    [site, "aesthetic.computer/lib/disk.mjs"],
    [site, "aesthetic.computer/lib/kidlisp-url.mjs"],
    [site, manifest],
    [site, "aesthetic.computer/lib/" + filename],
  ];
  if (laklok) {
    paths.push([site, "aesthetic.computer/disks/laklok.mjs"], [site, "aesthetic.computer/disks/chat.mjs"]);
  } else {
    paths.push([rax, "client.mjs"], [rax, "bowl-ship.mjs"]);
  }
  const files = [];
  for (const [origin, path] of paths) {
    const url = origin + "/" + path;
    const expected = sha(
      read(revision, (origin === site ? "system/public/" : "rax/") + path),
    );
    for (const withOrigin of [false, true]) {
      const headers = { "accept-encoding": "br" };
      if (withOrigin) headers.origin = origin;
      const response = await request(url, {
        headers,
        redirect: "manual",
        signal: AbortSignal.timeout(20000),
      });
      const bytes = Buffer.from(await response.arrayBuffer());
      const sha256 = sha(bytes);
      files.push({
        url,
        withOrigin,
        status: response.status,
        cache: response.headers.get("cf-cache-status"),
        colo: response.headers.get("cf-ray")?.split("-").at(-1) ?? null,
        policy: response.headers.get("cache-control"),
        encoding: response.headers.get("content-encoding"),
        decodedBytes: bytes.length,
        sha256,
        expected,
        matches: response.status === 200 && sha256 === expected,
      });
    }
  }
  const endRevision = await servedRevision(request, site);
  const ok = revision === endRevision && files.every((file) => file.matches);
  return { at: new Date().toISOString(), revision, endRevision, ok, files };
}

if (import.meta.main) {
  const result = await checkEdge(fetch, committed, { laklok: process.argv.includes("--laklok") });
  console.log(JSON.stringify(result, null, 2));
  if (!result.ok) process.exitCode = 1;
}
