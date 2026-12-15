// Current v11 holdings are distinct from purchase history and AC authorship.
export const V11 = 'KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB';
const MARKET = 'KT1SwbTqhSKF6Pdokiu1K4Fpi17ahPPzmt1X';
const BURN = 'tz1burnburnburnburnburnburnburjAYjjX';
const API = 'https://api.tzkt.io/v1';

export async function readTzkt(path) {
  const res = await fetch(API + path, {signal: AbortSignal.timeout(15000)});
  if (!res.ok) throw Error('TzKT HTTP ' + res.status);
  return res.json();
}

async function pages(path) {
  const rows = [];
  for (;;) {
    const batch = await readTzkt(path + '&limit=1000&offset=' + rows.length);
    if (!Array.isArray(batch)) throw Error('Invalid TzKT response');
    rows.push(...batch);
    if (batch.length < 1000) return rows;
  }
}

export function groupHoldings(rows) {
  const holders = new Map();
  const seen = new Set();
  for (const row of rows) {
    const address = row['account.address'];
    const tokenId = row['token.tokenId'];
    if (!address || tokenId == null || !/^\d+$/.test(tokenId) || !/^\d+$/.test(row.balance)) {
      throw Error('Missing balance fields');
    }
    if (!Number(row.balance) || address === BURN) continue;
    if (seen.has(String(tokenId))) throw Error('Conflicting Keep balances');
    seen.add(String(tokenId));
    if (!holders.has(address)) holders.set(address, {address, alias: row['account.alias'], tokens: []});
    holders.get(address).tokens.push({
      tokenId: String(tokenId), name: row['token.metadata.name'] || '#' + tokenId,
      thumbnailUri: row['token.metadata.thumbnailUri'], artifactUri: row['token.metadata.artifactUri'],
    });
  }
  return [...holders.values()].sort((a,b) => b.tokens.length - a.tokens.length || a.address.localeCompare(b.address));
}

export async function loadHoldings(contract = V11) {
  return groupHoldings(await pages('/tokens/balances?token.contract=' + contract +
    '&balance.gt=0&select=account.address,account.alias,balance,token.tokenId,token.metadata.name,token.metadata.thumbnailUri,token.metadata.artifactUri'));
}

export function matchSales(transfers, calls) {
  const settlements = new Map();
  for (const call of calls) {
    if (call.status !== 'applied' || call.target?.address !== MARKET) continue;
    const type = call.parameter?.entrypoint;
    if (!['fulfill_ask', 'fulfill_ask_bulk', 'fulfill_offer'].includes(type)) continue;
    settlements.set(call.hash + ':' + call.counter, call);
  }
  const sales = [];
  for (const tx of transfers) {
    if (tx.status !== 'applied' || tx.target?.address !== V11 || tx.sender?.address !== MARKET ||
        tx.parameter?.entrypoint !== 'transfer') continue;
    const call = settlements.get(tx.hash + ':' + tx.counter);
    if (!call) continue;
    const moves = tx.parameter.value.flatMap(batch => batch.txs);
    for (const move of moves) {
      if (move.amount !== '1' || !move.to_ || move.to_ === BURN) continue;
      const single = call.parameter.entrypoint === 'fulfill_ask' && moves.length === 1;
      sales.push({hash: tx.hash, date: tx.timestamp, buyer: move.to_, tokenId: String(move.token_id),
        price: single ? call.amount / 1e6 : null});
    }
  }
  return sales;
}

export async function recentSales() {
  const path = '/operations/transactions?status=applied&target=';
  const transfers = await readTzkt(path + V11 + '&entrypoint=transfer&sender=' + MARKET + '&sort.desc=id&limit=30');
  if (!Array.isArray(transfers)) throw Error('Invalid transfers');
  if (!transfers.length) return [];
  const levels = [...new Set(transfers.map(tx => tx.level))].join(',');
  const calls = await pages(path + MARKET + '&level.in=' + levels);
  return matchSales(transfers, calls).slice(0, 10);
}

export async function countMinters() {
  const addresses = await pages('/tokens?contract=' + V11 + '&select=firstMinter.address');
  if (addresses.some(a => !a)) throw Error('Missing first minter');
  return new Set(addresses).size;
}
