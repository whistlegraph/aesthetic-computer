#!/usr/bin/env node
// 🪙 A rax release, minted as a 1/1 on Teia by rax's own wallet
// (rax.aesthetic.tez, 2026-11-30, @jeffrey: "bringing tezos energy into rax").
//
//   notes   the commits that touched rax/ since the last minted release
//   video   a short take in a local rax, recorded headless (mp4 + a thumbnail)
//   pin     video, thumbnail and TZIP-21 metadata through AC's IPFS node
//   mint    mint_OBJKT on the hic et nunc minter, signed by the rax wallet
//   list    a swap on Teia's marketplace, so teia.art shows a buy button
//
// Every stage writes into rax/changelog/<slug>.token.json as it lands, so a
// failed run resumes where it stopped and a finished one never mints twice.
//
//   node rax/bin/changelog-token.mjs --dry            # notes, video, metadata; nothing leaves
//   node rax/bin/changelog-token.mjs                  # the lot
//   --from <ref> --to <ref>   commit range (default: last receipt's `to` … origin/main)
//   --title "…"               token name (default: the newest commit's subject)
//   --look <module>           drives the take: export default async (page, { delay }) => {}
//   --seconds 14              length of the take
//
// Secrets: RAX_KEY from the vault (tezos/rax/.env, or --env <file>); an
// @jeffrey AC session (~/.ac-token or AC_TOKEN) for /api/ipfs-add.
// Tuning: RAX_TOKEN_PRICE_XTZ (5), RAX_TOKEN_EDITIONS (1), RAX_TOKEN_ROYALTIES_PERMILLE (150).
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, readdirSync, writeFileSync, renameSync } from 'node:fs';
import { createRequire } from 'node:module';
import { mkdtemp } from 'node:fs/promises';
import { once } from 'node:events';
import { tmpdir, homedir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { setTimeout as delay } from 'node:timers/promises';

const HERE = dirname(fileURLToPath(import.meta.url));
const RAX = resolve(HERE, '..');
const REPO = resolve(RAX, '..');
const LOG = resolve(RAX, 'changelog');
const OUT = resolve(LOG, 'out');

const SIGNER = 'tz1cgAf93YJoP8U4ErZ7eQVY75g2nV2KLp23'; // rax.aesthetic.tez
const HEN_MINTER = 'KT1Hkg5qeNhfwpKW4fXvq7HGZB9z2EnmCCA9';
const HEN_OBJKTS = 'KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton';
const TEIA_MARKET = 'KT1PHubm9HtyQEJ4BBpMTVomq6mhbfNZ9z5w';
const RPC = process.env.TEZOS_RPC || 'https://rpc.tzkt.io/mainnet';
const TZKT = 'https://api.tzkt.io/v1';
const AC = process.env.AC_URL || 'https://aesthetic.computer';
const PRICE_XTZ = Number(process.env.RAX_TOKEN_PRICE_XTZ || 5);
const EDITIONS = Number(process.env.RAX_TOKEN_EDITIONS || 1);
const ROYALTIES = Number(process.env.RAX_TOKEN_ROYALTIES_PERMILLE || 150);
const MIN_BALANCE_XTZ = 0.3;

const argv = process.argv.slice(2), flags = { env: [] };
for (let i = 0; i < argv.length; i++) {
  if (!argv[i].startsWith('--')) continue;
  const k = argv[i].slice(2), nx = argv[i + 1];
  const v = nx !== undefined && !nx.startsWith('--') ? (i++, nx) : true;
  if (k === 'env') flags.env.push(v); else flags[k] = v;
}
const fail = (message) => { console.error(`✗ ${message}`); process.exit(1); };
const git = (...args) => execFileSync('git', ['-C', REPO, ...args], { encoding: 'utf8' }).trim();

// ── 0. the release ───────────────────────────────────────────────────────
mkdirSync(OUT, { recursive: true });
const receipts = readdirSync(LOG).filter((f) => f.endsWith('.token.json')).sort();
const last = receipts.length ? JSON.parse(readFileSync(join(LOG, receipts.at(-1)), 'utf8')) : null;
const open = last && !last.listed ? last : null; // an unfinished one is resumed, not begun again
const to = open?.to || git('rev-parse', '--short=10', typeof flags.to === 'string' ? flags.to : 'origin/main');
const from = open?.from || (typeof flags.from === 'string' ? git('rev-parse', '--short=10', flags.from) : last?.to);
if (!from) fail('no earlier release: give --from <ref>');
const lines = git('log', '--no-merges', '--format=%h\t%s', `${from}..${to}`, '--', 'rax/').split('\n').filter(Boolean)
  .map((l) => { const [hash, ...rest] = l.split('\t'); return { hash, subject: rest.join('\t').replace(/^rax:\s*/i, '') }; });
if (!lines.length) fail(`nothing in rax/ between ${from} and ${to}`);
const slug = open?.slug || `rax-${new Date().toISOString().slice(0, 10)}-${to.slice(0, 7)}`;
const receiptPath = join(LOG, `${slug}.token.json`);
const receipt = open || { slug, from, to };
const save = () => writeFileSync(receiptPath, JSON.stringify(receipt, null, 2) + '\n');
const sentence = (s) => s.split(/ — |; /)[0].replace(/\s+/g, ' ').trim();
receipt.title ||= (typeof flags.title === 'string' ? flags.title : sentence(lines[0].subject)).slice(0, 80);
receipt.changes ||= lines.map(({ hash, subject }) => `· ${sentence(subject)} (${hash})`);
console.log(`▸ ${slug}: "${receipt.title}" — ${lines.length} change${lines.length === 1 ? '' : 's'} (${from}…${to})`);
if (receipt.listed) { console.log(`✓ already minted and listed: ${receipt.teiaUrl}`); process.exit(0); }

const description = () => [
  `rax, ${receipt.to}: what changed.`, '', ...receipt.changes.slice(0, 24),
  ...(receipt.changes.length > 24 ? [`· and ${receipt.changes.length - 24} more`] : []), '',
  'Play at https://rax.ac',
  `Tezos 4 Braincells: five tez or so buys 250,000 Braincells at ${AC}/braincells. Spend them building in rax.`,
].join('\n');

// ── 1. the take ──────────────────────────────────────────────────────────
// A local rax (fresh state, no production data), one body signed in by name,
// recorded by the browser; the seconds before it is seated are cut.
const video = join(OUT, `${slug}.mp4`), thumb = join(OUT, `${slug}-thumb.jpg`);
if (!existsSync(video)) {
  const require = createRequire(join(REPO, 'package.json'));
  const { chromium } = require('playwright');
  const { createRaxServer } = await import(pathToFileURL(join(RAX, 'server.mjs')).href);
  const look = typeof flags.look === 'string' ? (await import(pathToFileURL(resolve(flags.look)).href)).default : walkAround;
  const seconds = Number(flags.seconds || 14);
  const app = createRaxServer({ guests: true, stateDir: await mkdtemp(join(tmpdir(), 'rax-take-')), listHandles: async () => ['rax'],
    verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const raw = await mkdtemp(join(tmpdir(), 'rax-take-video-'));
  const browser = await chromium.launch({ channel: 'chrome', headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
  const size = { width: 1280, height: 720 };
  const context = await browser.newContext({ viewport: size, recordVideo: { dir: raw, size } });
  const page = await context.newPage();
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => { window.acTOKEN = 'rax'; });
  const opened = Date.now();
  await page.goto(`http://127.0.0.1:${app.server.address().port}/`);
  for (const end = Date.now() + 25000; Date.now() < end; await delay(100)) {
    const s = await page.evaluate(() => window.rax?.state()).catch(() => null);
    if (s?.you?.seated) break;
  }
  const start = (Date.now() - opened) / 1000;
  await look(page, { delay, seconds });
  const left = seconds - ((Date.now() - opened) / 1000 - start);
  if (left > 0) await delay(left * 1000);
  const recording = await page.video().path();
  await context.close(); await browser.close(); app.server.close();
  if (errors.length) fail(`the take had page errors: ${errors.slice(0, 3).join(' | ')}`);
  execFileSync('ffmpeg', ['-y', '-loglevel', 'error', '-ss', start.toFixed(2), '-i', recording, '-t', String(seconds),
    '-c:v', 'libx264', '-pix_fmt', 'yuv420p', '-crf', '20', '-movflags', '+faststart', '-an', video + '.part.mp4']);
  renameSync(video + '.part.mp4', video);
  execFileSync('ffmpeg', ['-y', '-loglevel', 'error', '-ss', '2', '-i', video, '-frames:v', '1', '-vf', 'scale=640:-2', '-q:v', '3', thumb]);
  console.log(`  ✓ take ${video}`);
}
// The default take: arrive, look round, walk a little.
async function walkAround(page, { delay }) {
  await page.mouse.click(640, 360);
  await delay(2500);
  await page.keyboard.down('ArrowLeft'); await delay(2600); await page.keyboard.up('ArrowLeft');
  await page.keyboard.down('KeyW'); await delay(2200); await page.keyboard.up('KeyW');
  await page.keyboard.down('ArrowRight'); await delay(1800); await page.keyboard.up('ArrowRight');
}

const metadataFor = (uris) => ({
  name: receipt.title,
  description: description(),
  tags: ['rax', 'aesthetic.computer', 'changelog', 'devlog', 'game'],
  symbol: 'OBJKT',
  artifactUri: uris.video,
  displayUri: uris.video,
  thumbnailUri: uris.thumb,
  creators: [SIGNER],
  formats: [{ uri: uris.video, mimeType: 'video/mp4', dimensions: { value: '1280x720', unit: 'px' } }, { uri: uris.thumb, mimeType: 'image/jpeg' }],
  decimals: 0,
  isBooleanAmount: EDITIONS === 1,
  shouldPreferSymbol: false,
  date: new Date().toISOString(),
});

if (flags.dry) {
  receipt.dryRun = true; save();
  console.log('\n' + JSON.stringify(metadataFor({ video: '(pinned mp4)', thumb: '(pinned jpg)' }), null, 2));
  console.log(`\n· dry run: nothing pinned, minted or listed. Receipt ${receiptPath}`);
  process.exit(0);
}
delete receipt.dryRun;

// ── 2. pin ───────────────────────────────────────────────────────────────
async function acToken() {
  if (process.env.AC_TOKEN) return process.env.AC_TOKEN;
  const file = join(homedir(), '.ac-token');
  if (!existsSync(file)) return null;
  const record = JSON.parse(readFileSync(file, 'utf8'));
  if (!record.expires_at || Date.now() < record.expires_at - 60_000) return record.access_token;
  const { freshSession } = await import(pathToFileURL(join(REPO, 'shared', 'ac-token.mjs')).href);
  return (await freshSession({ file })).access_token;
}
if (!receipt.metadataUri) {
  const token = await acToken();
  if (!token) fail('no AC session (~/.ac-token): sign in as @jeffrey with node tezos/ac-login.mjs');
  const pin = async (payload) => {
    const r = await fetch(`${AC}/api/ipfs-add`, { method: 'POST', headers: { authorization: `Bearer ${token}`, 'content-type': 'application/json' },
      body: JSON.stringify(payload), signal: AbortSignal.timeout(300000) });
    const j = await r.json().catch(() => ({}));
    if (!r.ok || !j.uri) throw new Error(`ipfs-add ${r.status}: ${JSON.stringify(j).slice(0, 200)}`);
    return j.uri;
  };
  const uris = {
    video: await pin({ name: `${slug}.mp4`, mimeType: 'video/mp4', base64: readFileSync(video).toString('base64') }),
    thumb: await pin({ name: `${slug}-thumb.jpg`, mimeType: 'image/jpeg', base64: readFileSync(thumb).toString('base64') }),
  };
  const metadata = metadataFor(uris);
  Object.assign(receipt, { artifactUri: uris.video, thumbnailUri: uris.thumb, metadataUri: await pin({ name: `${slug}.json`, json: metadata }) });
  save();
  console.log(`  ✓ pinned ${receipt.metadataUri}`);
}

// ── 3. mint ──────────────────────────────────────────────────────────────
for (const file of [...flags.env, join(homedir(), 'aesthetic-computer-vault', 'tezos', 'rax', '.env')]) {
  if (!existsSync(file)) continue;
  for (const line of readFileSync(file, 'utf8').split('\n')) {
    const m = line.match(/^\s*(?:export\s+)?([A-Z0-9_]+)\s*=\s*"?([^"\n]*)"?\s*$/);
    if (m && process.env[m[1]] === undefined) process.env[m[1]] = m[2];
  }
}
if (!process.env.RAX_KEY) fail('RAX_KEY not set (vault tezos/rax/.env)');
const require = createRequire(join(REPO, 'package.json'));
const { TezosToolkit } = require('@taquito/taquito');
const { InMemorySigner } = require('@taquito/signer');
const tezos = new TezosToolkit(RPC);
tezos.setProvider({ signer: await InMemorySigner.fromSecretKey(process.env.RAX_KEY) });
if ((await tezos.signer.publicKeyHash()) !== SIGNER) fail('RAX_KEY is not the rax wallet; refusing');
const balance = (await tezos.tz.getBalance(SIGNER)).toNumber() / 1e6;
if (balance < MIN_BALANCE_XTZ) fail(`the rax wallet holds ${balance} XTZ (< ${MIN_BALANCE_XTZ})`);
const tzkt = async (path) => (await fetch(`${TZKT}${path}`)).json();

if (receipt.tokenId === undefined) {
  if (!receipt.mintOp) {
    const minter = await tezos.contract.at(HEN_MINTER);
    const op = await minter.methodsObject.mint_OBJKT({ address: SIGNER, amount: String(EDITIONS),
      metadata: Buffer.from(receipt.metadataUri).toString('hex'), royalties: String(ROYALTIES) }).send();
    receipt.mintOp = op.hash; save();
    console.log(`  minting… ${op.hash}`);
    await op.confirmation(1);
  }
  for (let i = 0; i < 30 && receipt.tokenId === undefined; i++) {
    const txs = (await tzkt(`/operations/transactions/${receipt.mintOp}`)) || [];
    if (txs.find((tx) => tx.status !== 'applied')) fail('mint failed on chain');
    const ids = txs.map((tx) => tx.id).join(',');
    const [t] = ids ? await tzkt(`/tokens/transfers?transactionId.in=${ids}&token.contract=${HEN_OBJKTS}`) : [];
    if (t) { receipt.tokenId = t.token.tokenId; save(); break; }
    await delay(10000);
  }
  if (receipt.tokenId === undefined) fail('minted, but the indexer has not shown the token yet; run again to resume');
  console.log(`  ✓ minted OBJKT #${receipt.tokenId}`);
}

// ── 4. list ──────────────────────────────────────────────────────────────
const token = await tezos.contract.at(HEN_OBJKTS);
const market = await tezos.contract.at(TEIA_MARKET);
const op = await tezos.contract.batch()
  .withContractCall(token.methodsObject.update_operators([{ add_operator: { owner: SIGNER, operator: TEIA_MARKET, token_id: String(receipt.tokenId) } }]))
  .withContractCall(market.methodsObject.swap({ fa2: HEN_OBJKTS, objkt_id: String(receipt.tokenId), objkt_amount: String(EDITIONS),
    xtz_per_objkt: String(Math.round(PRICE_XTZ * 1e6)), royalties: String(ROYALTIES), creator: SIGNER }))
  .send();
await op.confirmation(1);
Object.assign(receipt, { listOp: op.hash, listed: true, editions: EDITIONS, priceXtz: PRICE_XTZ, teiaUrl: `https://teia.art/objkt/${receipt.tokenId}` });
save();
console.log(`✓ ${slug}: OBJKT #${receipt.tokenId}, ${EDITIONS} × ${PRICE_XTZ} XTZ on Teia: ${receipt.teiaUrl}`);
