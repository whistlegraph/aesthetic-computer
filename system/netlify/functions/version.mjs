// Returns deployed commit hash vs latest Tangled origin commit.
// Used by prompt.mjs to show version status on curtain UI

import fs from "fs";
import { commitInfo, deployPhase, deployStageAge, deployHistory, upcomingSubject } from "../../../lith/release-info.mjs";
import { clientTree } from "../../backend/build-ref.mjs";
import path from "path";
import { execFile } from "child_process";
import { promisify } from "util";

const execFileAsync = promisify(execFile);
const GIT_REMOTE_OVERRIDE = process.env.VERSION_GIT_REMOTE || "";
const GIT_BRANCH = process.env.VERSION_GIT_BRANCH || "main";
const TANGLED_REPO_URL =
  process.env.VERSION_TANGLED_REPO_URL ||
  "https://knot.aesthetic.computer/aesthetic.computer/core";
const RECENT_COMMIT_COUNT = 10;
const HISTORY_SCAN_LIMIT = 50;

// 📦 How long a matched-hash request is held open before answering "nothing
// changed", and how often the deployed commit is re-read while it waits.
// This used to be a flat 4s sleep, which cost one request per open tab every
// four seconds forever: 1,098,386 requests in the 24h of 2026-09-09, or 57.0%
// of everything aesthetic.computer served that day. Holding for 45s instead
// cuts that by ~11x, and because lith is one long-lived Express process the
// re-read below actually sees a new .commit-ref mid-request, so a deploy is
// still detected within a second rather than within the hold.
const LONG_POLL_MS = Number(process.env.VERSION_LONG_POLL_MS || 45000);
const LONG_POLL_TICK_MS = 1000;

// The unmatched-hash branch shells out to `git fetch`, and every boot calls it
// once with no `current` param. Cache the resolved payload briefly so a burst
// of boots shares one fetch instead of one apiece.
const REMOTE_CACHE_MS = 15000;
let remoteCache = { key: null, at: 0, value: null };

// Get deployed commit from file written during build/deploy.
// In Netlify Dev (local), the .commit-ref on disk is usually a stale leftover
// from a previous deploy, so fall back to `git rev-parse HEAD` instead — the
// running code *is* the current checkout, there's no real "deployment".
async function getDeployedCommit(repoRoot) {
  if (process.env.NETLIFY_DEV === "true" && repoRoot) {
    try {
      return await git(["rev-parse", "HEAD"], repoRoot);
    } catch (e) {
      // Fall through to the file-based lookup
    }
  }
  // Check multiple locations: Netlify writes to cwd/public/, lith deploy writes to system/public/
  const candidates = [
    path.join(process.cwd(), "public", ".commit-ref"),
    path.join(process.cwd(), "..", "system", "public", ".commit-ref"),
  ];
  for (const commitRefPath of candidates) {
    try {
      const commit = fs.readFileSync(commitRefPath, "utf8").trim();
      if (commit && commit.length >= 7) {
        return commit;
      }
    } catch (e) {
      // File doesn't exist or can't be read — try next
    }
  }
  return "unknown";
}

// The private products (No Paint's studio and the like) ship on their own
// clock with `ac-deploy products`, which rewrites .products-ref beside
// .commit-ref. A page served from a product folder watches this one.
function getDeployedProducts() {
  const candidates = [
    path.join(process.cwd(), "public", ".products-ref"),
    path.join(process.cwd(), "..", "system", "public", ".products-ref"),
  ];
  for (const file of candidates) {
    try {
      const revision = fs.readFileSync(file, "utf8").trim();
      if (revision.length >= 7) return revision;
    } catch {}
  }
  return "unknown";
}

function getRepoRoot() {
  const candidates = [
    path.resolve(process.cwd(), ".."),
    process.cwd(),
  ];

  return candidates.find((candidate) =>
    fs.existsSync(path.join(candidate, ".git"))
  ) || null;
}

async function git(args, repoRoot) {
  const { stdout } = await execFileAsync("git", ["-C", repoRoot, ...args], {
    timeout: 10000,
    maxBuffer: 1024 * 1024,
  });
  return stdout.trim();
}

function parseRecentCommits(rawLog) {
  if (!rawLog) return [];

  return rawLog
    .split("\n")
    .filter(Boolean)
    .map((line) => {
      const [hash = "", message = "no message", author = "unknown", date = null] = line.split("\t");
      return {
        hash: hash.slice(0, 7),
        message: message.slice(0, 60),
        // The longer cut, for change lists that show a commit's first sentence (aesel.app).
        summary: message.slice(0, 300),
        author,
        date,
      };
    });
}

async function getPreferredRemote(repoRoot) {
  if (GIT_REMOTE_OVERRIDE) return GIT_REMOTE_OVERRIDE;

  const remotes = (await git(["remote"], repoRoot))
    .split("\n")
    .map((remote) => remote.trim())
    .filter(Boolean);
  if (remotes.includes("tangled")) return "tangled";
  if (remotes.includes("origin")) return "origin";
  return remotes[0] || "origin";
}

async function getLatestFromTangled(repoRoot, deployedCommit, pathFilter) {
  const gitRemote = await getPreferredRemote(repoRoot);
  await git(["fetch", "--quiet", gitRemote, GIT_BRANCH], repoRoot);

  const remoteRef = `${gitRemote}/${GIT_BRANCH}`;
  const latestCommit = await git(["rev-parse", remoteRef], repoRoot);
  let behindBy = 0;

  if (deployedCommit !== "unknown" && latestCommit) {
    try {
      behindBy = Number(
        await git(["rev-list", "--count", `${deployedCommit}..${remoteRef}`], repoRoot)
      ) || 0;
    } catch {
      behindBy = HISTORY_SCAN_LIMIT;
    }
  }

  // Optional path filter: callers can ask for "only commits that
  // touched <path>", e.g. ?path=slab/menuband for the Menu Band landing
  // page's recent-changes section. Validated against a conservative
  // allowlist so we never invoke `git log -- <user-controlled-path>`
  // with characters that could escape into git's argument grammar.
  const logArgs = [
    "log",
    remoteRef,
    `--max-count=${RECENT_COMMIT_COUNT}`,
    "--pretty=format:%H\t%s\t%an\t%cI",
  ];
  if (pathFilter) {
    logArgs.push("--", pathFilter);
  }
  const recentRaw = await git(logArgs, repoRoot);

  return {
    latestCommit,
    behindBy,
    recentCommits: parseRecentCommits(recentRaw),
  };
}

async function getLatestFromTangledMirror(deployedCommit) {
  const output = await git(
    ["ls-remote", TANGLED_REPO_URL, `refs/heads/${GIT_BRANCH}`],
    process.cwd(),
  );
  const latestCommit = output.split(/\s+/)[0] || "";
  const behindBy =
    deployedCommit !== "unknown" &&
    latestCommit &&
    latestCommit.startsWith(deployedCommit.slice(0, 7))
      ? 0
      : HISTORY_SCAN_LIMIT;

  return {
    latestCommit,
    behindBy,
    recentCommits: latestCommit
      ? [{
          hash: latestCommit.slice(0, 7),
          message: "latest on Tangled",
          author: "tangled.org/aesthetic.computer/core",
          date: null,
        }]
      : [],
  };
}

export default async (request) => {
  // 🚀 The deploy badge's details (prompt.mjs): the stage, how long it has run, what is landing and how long recent deploys took.
  if (new URL(request.url).searchParams.has("rollout")) {
    const phase = deployPhase();
    return Response.json({ deploying: phase > 0, phase, phaseAge: deployStageAge(), upcoming: phase ? upcomingSubject() : "", history: deployHistory() },
      { headers: { "Cache-Control": "no-store" } });
  }
  const repoRoot = getRepoRoot();
  let deployedCommit = await getDeployedCommit(repoRoot);
  const url = new URL(request.url);
  const clientHash = url.searchParams.get("current");
  const rawPath = url.searchParams.get("path") || "";
  // Conservative allowlist: alphanumerics, dot, slash, dash, underscore.
  // This blocks shell metacharacters and `--` injection so a malicious
  // ?path= value can't slip a flag into the `git log` invocation.
  const pathFilter = /^[A-Za-z0-9._\/-]{1,128}$/.test(rawPath) && !rawPath.startsWith("-")
    ? rawPath
    : "";

  // Long-poll mode: the client's hash matches what is deployed, so hold the
  // connection and re-read .commit-ref until it moves or the hold expires.
  // Falling out of the loop with a changed commit drops through to the full
  // payload below, which is what the client reads as "a deploy happened".
  // A client that also sends ?products=<hash> is released when the private
  // products move too, so a products-only release reloads its pages.
  let deployedProducts = getDeployedProducts();
  const clientProducts = url.searchParams.get("products");
  const matches = () => clientHash === deployedCommit.slice(0, 7) &&
    (!clientProducts || clientProducts === deployedProducts.slice(0, 7));
  const observed = url.searchParams.get("deploy");
  if (clientHash) {
    const deadline = Date.now() + LONG_POLL_MS;
    for (;;) {
      const phase = deployPhase();
      const pending = phase > 0;
      // Opted-in workers get a phase change immediately. While the release is
      // underway, wait for cutover and verification before offering its revision.
      if (!(observed !== null && pending) && !matches()) break;
      if ((observed !== null && pending !== (observed === "1")) ||
          (url.searchParams.has("phase") && Number(url.searchParams.get("phase")) !== phase) ||
          Date.now() >= deadline || request.signal?.aborted) {
        return Response.json({ changed: false, deployed: clientHash, products: deployedProducts.slice(0, 7), deploying: pending, phase },
          { headers: { "Cache-Control": "no-store" } });
      }
      await new Promise(r => setTimeout(r, LONG_POLL_TICK_MS));
      deployedCommit = await getDeployedCommit(repoRoot);
      deployedProducts = getDeployedProducts();
    }
  }

  const phase = deployPhase();
  const commit = await commitInfo(repoRoot, deployedCommit);
  // 🌳 What a page actually loads; a new deploy with the same tree is not an update to it.
  const client = await clientTree(deployedCommit);
  try {
    const cacheKey = `${deployedCommit}:${pathFilter}`;
    let resolved;
    if (remoteCache.key === cacheKey && Date.now() - remoteCache.at < REMOTE_CACHE_MS) {
      resolved = remoteCache.value;
    } else {
      resolved = repoRoot
        ? await getLatestFromTangled(repoRoot, deployedCommit, pathFilter)
        : await getLatestFromTangledMirror(deployedCommit);
      remoteCache = { key: cacheKey, at: Date.now(), value: resolved };
    }
    const { latestCommit, behindBy, recentCommits } = resolved;

    const status = behindBy === 0 ? "current" : "behind";

    return new Response(
      JSON.stringify({
        deployed: deployedCommit.slice(0, 7),
        deploying: phase > 0, phase, commit,
        products: deployedProducts.slice(0, 7),
        client,
        latest: latestCommit?.slice(0, 7),
        status,
        behindBy,
        timestamp: new Date().toISOString(),
        recentCommits, // Include recent commits for ticker
      }),
      {
        headers: {
          "Content-Type": "application/json",
          "Cache-Control": "no-store", // Deployment state must survive reloads fresh.
        },
      }
    );
  } catch (e) {
    return new Response(
      JSON.stringify({
        deployed: deployedCommit.slice(0, 7),
        deploying: phase > 0, phase, commit,
        products: deployedProducts.slice(0, 7),
        client,
        status: "unknown",
        error: e.message,
      }),
      {
        status: 200, // Return 200 even on error so UI can handle gracefully
        headers: {
          "Content-Type": "application/json",
          "Cache-Control": "no-store",
        },
      }
    );
  }
};

export const config = { path: "/api/version" };
