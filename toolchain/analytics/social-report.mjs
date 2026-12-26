// social-report — AC's social accounts for the network report: Instagram
// posts in the window with their insights (official Graph API through
// toolchain/instagram/ig.mjs, vault tokens), Bluesky's public profile and
// posts, TikTok's public profile page and video list (yt-dlp, no key), and X
// counts and posts (toolchain/x/x.mjs). Read-only. Each account fails on its
// own. TikTok and X answers are kept on disk: the snapshot timer asks every ten
// minutes, X bills per read, and TikTok blocks a host that asks too often.
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { mkdir, readFile, rename, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { INSTAGRAM_ACCOUNTS, X_ACCOUNTS, credentialStatus } from "../vault/credentials.mjs";

const pexec = promisify(execFile);
const BSKY = "https://public.api.bsky.app/xrpc";
const TIKTOK_ACCOUNTS = ["whistlegraph", "aesthetic.computer"];
const TIKTOK_KEEP_MS = 3600_000;
const X_KEEP_MS = 12 * 3600_000;
const X_POSTS = 10; // per account per read; X bills each one
const KEPT = join(homedir(), ".local/share/ac/analytics/social");
const BROWSER = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36";

const reason = error => String(error.stderr || error.message).trim().split("\n").at(-1).slice(0, 200);

// The answer on disk while it is young, else a new one. When the new read
// fails, the old answer returns with the failure beside it.
export async function kept(name, maxAge, read, dir = KEPT) {
  const path = join(dir, `${name}.json`);
  const old = await readFile(path, "utf8").then(JSON.parse).catch(() => null);
  if (old && Date.now() - old.at < maxAge) return { ...old.value, readAt: new Date(old.at).toISOString() };
  try {
    const at = Date.now(), value = await read();
    await mkdir(dir, { recursive: true });
    await writeFile(`${path}.${process.pid}`, JSON.stringify({ at, value }));
    await rename(`${path}.${process.pid}`, path);
    return { ...value, readAt: new Date(at).toISOString() };
  } catch (error) {
    if (!old) throw error;
    return { ...old.value, readAt: new Date(old.at).toISOString(), refreshFailed: reason(error) };
  }
}

const within = (posts, hours) => posts.filter(post => Date.parse(post.at) >= Date.now() - hours * 3600_000);

async function instagram(root, account, hours) {
  if (credentialStatus(`instagram:${account}`).state !== "ready") return { account, unavailable: "not provisioned on this host" };
  try {
    const { stdout } = await pexec(process.execPath, [join(root, "toolchain/instagram/ig.mjs"), "--as", account, "recent", "--hours", String(hours), "--json"],
      { cwd: root, timeout: 120_000, maxBuffer: 4 * 1024 * 1024 });
    return JSON.parse(stdout.slice(stdout.indexOf("{")));
  } catch (error) { return { account, unavailable: reason(error) }; }
}

async function bluesky(actor, hours) {
  try {
    const get = async path => (await fetch(`${BSKY}/${path}`, { signal: AbortSignal.timeout(15_000) })).json();
    const profile = await get(`app.bsky.actor.getProfile?actor=${actor}`);
    const feed = await get(`app.bsky.feed.getAuthorFeed?actor=${actor}&limit=50&filter=posts_no_replies`);
    const since = Date.now() - hours * 3600_000;
    const posts = (feed.feed || []).map(item => item.post).filter(post => post && Date.parse(post.record?.createdAt) >= since)
      .map(post => ({ at: post.record.createdAt, text: String(post.record.text || "").split("\n")[0].slice(0, 100),
        likes: post.likeCount, reposts: post.repostCount, replies: post.replyCount, quotes: post.quoteCount,
        url: `https://bsky.app/profile/${actor}/post/${post.uri.split("/").at(-1)}` }));
    return { account: `@${profile.handle}`, followers: profile.followersCount, posts: profile.postsCount, recent: posts };
  } catch (error) { return { account: `@${actor}`, unavailable: String(error.message).slice(0, 200) }; }
}

// One line of yt-dlp's flat playlist JSON as a post.
export function tiktokPost(handle, row) {
  return { id: row.id, at: new Date(row.timestamp * 1000).toISOString(), title: String(row.title || "").split("\n")[0].slice(0, 100),
    views: row.view_count ?? null, likes: row.like_count ?? null, comments: row.comment_count ?? null, shares: row.repost_count ?? null,
    url: `https://www.tiktok.com/@${handle}/video/${row.id}` };
}

async function readTiktok(handle) {
  const profile = async () => {
    const page = await (await fetch(`https://www.tiktok.com/@${handle}`, { headers: { "User-Agent": BROWSER }, signal: AbortSignal.timeout(12_000) })).text();
    const stats = JSON.parse(page.match(/"statsV2":(\{[^}]*\})/)?.[1] || "null");
    if (!stats) throw new Error("TikTok's profile page carried no stats");
    return { followers: Number(stats.followerCount), likes: Number(stats.heartCount), videos: Number(stats.videoCount) };
  };
  const videos = async () => {
    const { stdout } = await pexec("yt-dlp", ["--flat-playlist", "--playlist-end", "30", "--dump-json", "--no-warnings", `https://www.tiktok.com/@${handle}`],
      { timeout: 45_000, maxBuffer: 16 * 1024 * 1024 });
    return stdout.trim().split("\n").filter(Boolean).map(JSON.parse).filter(row => row.timestamp).map(row => tiktokPost(handle, row));
  };
  const [counts, posts] = await Promise.allSettled([profile(), videos()]);
  if (counts.status === "rejected" && posts.status === "rejected") throw posts.reason;
  return { ...(counts.value || { countsUnavailable: reason(counts.reason) }),
    ...(posts.value ? { posts: posts.value } : { posts: [], postsUnavailable: reason(posts.reason) }) };
}

async function tiktok(handle, hours) {
  const account = `@${handle}`;
  try {
    const value = await kept(`tiktok-${handle}`, TIKTOK_KEEP_MS, () => readTiktok(handle));
    return { account, ...value, posts: within(value.posts, hours) };
  } catch (error) { return { account, unavailable: reason(error) }; }
}

// Any X account is readable with the first account's keys; its own keys are
// only needed to post as it.
async function x(root, account, hours) {
  const reader = Object.keys(X_ACCOUNTS).find(name => credentialStatus(`x:${name}`).state === "ready");
  if (!reader) return { account, unavailable: "not provisioned on this host" };
  try {
    const value = await kept(`x-${account}`, X_KEEP_MS, async () => {
      const { stdout } = await pexec(process.execPath, [join(root, "toolchain/x/x.mjs"), "--as", reader, "timeline", account, "--max-results", String(X_POSTS)], { cwd: root, timeout: 40_000 });
      const { of, metrics, posts } = JSON.parse(stdout);
      return { account: of, followers: metrics.followers_count, following: metrics.following_count, posts: metrics.tweet_count,
        recent: posts.map(post => ({ at: post.createdAt, text: post.text.split("\n")[0].slice(0, 100), views: post.metrics?.impression_count ?? null,
          likes: post.metrics?.like_count, reposts: post.metrics?.retweet_count, replies: post.metrics?.reply_count, quotes: post.metrics?.quote_count, url: post.url })) };
    });
    return { ...value, recent: within(value.recent, hours) };
  } catch (error) { return { account, unavailable: reason(error) }; }
}

export async function socialReport({ root, hours = 24 }) {
  const [ig, tt, bsky, xs] = await Promise.all([
    Promise.all(Object.keys(INSTAGRAM_ACCOUNTS).map(account => instagram(root, account, hours))),
    Promise.all(TIKTOK_ACCOUNTS.map(handle => tiktok(handle, hours))),
    bluesky("aesthetic.computer", hours),
    Promise.all(Object.keys(X_ACCOUNTS).map(account => x(root, account, hours))),
  ]);
  return { hours, instagram: ig, tiktok: tt, bluesky: bsky, x: xs,
    note: "Instagram views/reach come from Meta's insights and lag by minutes to hours. TikTok is its public page and newest 30 videos, read at most hourly. X is the newest 10 posts, without replies or reposts, read at most every 12 hours because X bills per read." };
}
