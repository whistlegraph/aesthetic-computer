import { readFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';

export const configDir = join(homedir(), '.config', 'rax-discord');
export const configFile = join(configDir, 'presence.json');
export const game = 'https://rax.ac/';
const roster = 'https://aesthetic.computer/rax/people';
export const snowflake = value => typeof value === 'string' && /^\d{17,20}$/.test(value);
export const validHandle = value => typeof value === 'string' && /^[a-z0-9]+([._][a-z0-9]+)*$/.test(value) && value.length <= 16;

export function settings() {
  try {
    const { handle, application } = JSON.parse(readFileSync(configFile, 'utf8'));
    if (validHandle(handle)) return { handle, application: snowflake(application) ? application : null };
  } catch (error) {
    if (error.code !== 'ENOENT') throw Error('Check the Rax Discord settings file.');
  }
  return {};
}

// Origin is the stage, not a map block. Never count watchers or expose coordinates.
export function seated(snapshot, handle, now = Date.now()) {
  if (!validHandle(handle) || !Number.isFinite(snapshot?.at) || Math.abs(now - snapshot.at) > 45000 ||
      !Array.isArray(snapshot.stage?.bodies) || !Array.isArray(snapshot.people)) {
    throw Error('No fresh player list from Rax.');
  }
  const match = person => typeof person?.handle === 'string' && person.handle.toLowerCase() === handle;
  return snapshot.stage.bodies.some(match) || snapshot.people.some(match);
}

async function readRoster() {
  for (let attempt = 0; attempt < 2; attempt++) {
    try {
      const response = await fetch(roster, { signal: AbortSignal.timeout(3500), redirect: 'error', cache: 'no-store' });
      if (!response.ok) break;
      return await response.json();
    } catch (error) {
      if (attempt) throw error;
    }
  }
  throw Error('Rax player list unavailable.');
}

// A client can request status and preview concurrently. Share only in-flight reads.
let pending;
export async function playing(handle) {
  pending ??= readRoster().finally(() => { pending = undefined; });
  return seated(await pending, handle);
}
