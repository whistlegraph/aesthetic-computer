// The v11 big maps contain the original byte fields. A marketplace's cached
// thumbnail or the contract's current mint defaults can tell a different story.
import { readTzkt, V11 } from './collection.mjs';

const gateway = 'https://ipfs.aesthetic.computer/ipfs/';
const decoder = new TextDecoder('utf-8', { fatal: true });

function utf8(hex) {
  if (typeof hex !== 'string' || !hex || hex.length % 2 || /[^a-f0-9]/i.test(hex)) return null;
  try {
    return decoder.decode(Uint8Array.from(hex.match(/../g), pair => parseInt(pair, 16)));
  } catch { return null; }
}

// TZIP-21 amounts are integers in units of 10^-decimals. Preserve the
// recorded recipients, even when a treasury or a creator has since changed.
export function royaltyShares(hex) {
  try {
    const { decimals, shares } = JSON.parse(utf8(hex));
    if (!Number.isInteger(decimals) || decimals < 0 || decimals > 18 ||
        !shares || typeof shares !== 'object' || Array.isArray(shares)) return null;
    const unit = 10n ** BigInt(decimals);
    let total = 0n;
    const result = [];
    for (const [address, amount] of Object.entries(shares)) {
      if (!/^(?:tz[1-4]|KT1)[1-9A-HJ-NP-Za-km-z]{33}$/.test(address) ||
          !(typeof amount === 'string' || Number.isSafeInteger(amount)) ||
          !/^\d{1,19}$/.test(amount)) return null;
      const value = BigInt(amount);
      total += value;
      if (total > unit) return null;
      const hundred = value * 100n;
      const fraction = String(hundred % unit).padStart(decimals, '0').replace(/0+$/, '');
      result.push({address, percent: String(hundred / unit) + (fraction ? '.' + fraction : '') + '%'});
    }
    return result;
  } catch { return null; }
}

function activeValue(result, id) {
  const row = result.value;
  if (row?.active !== true || String(row.key) !== id) return null;
  return row.value;
}

export async function loadTokenRecord(tokenId) {
  const id = String(tokenId);
  if (!/^\d+$/.test(id)) throw Error('Invalid token ID');
  const path = '/contracts/' + V11 + '/bigmaps/';
  const [meta, lock] = await Promise.allSettled(['token_metadata', 'metadata_locked']
    .map(map => readTzkt(path + map + '/keys/' + id)));
  const row = activeValue(meta, id);
  const fields = String(row?.token_id) === id ? row.token_info : null;
  const locked = activeValue(lock, id);
  const uri = utf8(fields?.artifactUri);
  // Accept single-file IPFS references only. Never substitute the display URI.
  const cid = /^ipfs:\/\/(Qm[1-9A-HJ-NP-Za-km-z]{44}|b[a-z2-7]{20,120})$/.exec(uri)?.[1];
  return {
    locked: typeof locked === 'boolean' ? locked : null,
    shares: royaltyShares(fields?.royalties),
    artifact: cid ? {uri, url: gateway + cid} : null,
  };
}

async function saveHTML(artifact, name) {
  const res = await fetch(artifact.url, {credentials:'omit', signal:AbortSignal.timeout(30000)});
  if (res.status !== 200) throw Error('IPFS file unavailable');
  const bytes = await res.blob();
  if (!/^\s*<(?:!doctype\s+html|html)\b/i.test(await bytes.slice(0, 1024).text())) {
    throw Error('Expected a complete HTML document');
  }
  // A cross-origin download attribute alone navigates to the file. Use the
  // untouched response bytes and never execute token HTML in the Keep origin.
  const url = URL.createObjectURL(bytes.slice(0, bytes.size, 'application/octet-stream'));
  const a = document.createElement('a');
  a.href = url;
  a.download = name.replace(/[^a-z0-9_$-]/gi, '_') + '.html';
  document.body.append(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(url), 60000);
}

function link(label, href) {
  const a = document.createElement('a');
  a.textContent = label;
  a.href = href;
  a.target = '_blank';
  a.rel = 'noopener noreferrer';
  return a;
}

// Shared by the public Keep and the contract inspector. Each selection owns
// its own element so a slow response cannot overwrite a newer selection.
export async function showTokenRecord(host, tokenId, name, contract) {
  if (contract !== V11) throw Error('Unsupported Keeps contract');
  const panel = document.createElement('div');
  panel.className = 'keep-record';
  panel.textContent = 'Reading token…';
  host.replaceChildren(panel);
  const {locked, shares, artifact} = await loadTokenRecord(tokenId);
  if (panel.parentNode !== host) return;
  panel.replaceChildren();
  function row(label, content) {
    const line = document.createElement('div');
    const key = document.createElement('span');
    key.textContent = label;
    line.append(key, content);
    panel.append(line);
  }
  const metadata = link(locked === null ? 'Unavailable' : locked ? 'Permanently locked' : 'Unlocked',
    'https://api.tzkt.io/v1/contracts/' + V11 + '/bigmaps/metadata_locked/keys/' + tokenId);
  row('Metadata', metadata);
  const recipients = document.createElement('span');
  if (!shares) recipients.textContent = 'Unavailable';
  else if (!shares.length) recipients.textContent = 'None';
  else for (const {address, percent} of shares) {
    const a = link(percent + ' ' + address.slice(0, 6) + '…' + address.slice(-4), 'https://tzkt.io/' + address);
    a.title = address;
    a.setAttribute('aria-label', percent + ' to ' + address);
    recipients.append(a);
  }
  row('Royalties', recipients);
  if (!artifact) {
    row('Token file', 'Unavailable');
    return;
  }
  const actions = document.createElement('section');
  const run = link('Run token file ↗', artifact.url);
  run.title = artifact.uri;
  const download = document.createElement('button');
  download.type = 'button';
  download.textContent = 'Download HTML';
  const status = document.createElement('output');
  download.addEventListener('click', async () => {
    download.disabled = true;
    status.textContent = 'Fetching HTML…';
    try {
      await saveHTML(artifact, name);
      status.textContent = '';
    } catch {
      status.textContent = 'Download failed. Try again or open the IPFS file.';
    } finally { download.disabled = false; }
  });
  actions.append(run, download);
  panel.append(actions, status);
}
