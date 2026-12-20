#!/usr/bin/env node
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, renameSync, writeFileSync, realpathSync } from 'node:fs';
import { createInterface } from 'node:readline/promises';
import { Writable } from 'node:stream';
import { dirname, join } from 'node:path';
import { homedir } from 'node:os';
import { randomUUID } from 'node:crypto';
import { vaultPath, resolveCredentials } from '../../vault/credentials.mjs';
import { handler, discord } from './server.mjs';
import { configFile, settings, validHandle, snowflake } from './rax.mjs';
import { socketPath } from './presence.mjs';

const service = 'rax-discord.service';
const system = (...args) => execFileSync('systemctl', ['--user', ...args], { stdio: 'inherit' });
function save(file, contents) {
  mkdirSync(dirname(file), { recursive: true, mode: 0o700 });
  const tmp = file + '.' + randomUUID();
  writeFileSync(tmp, contents, { mode: 0o600, flag: 'wx' });
  renameSync(tmp, file);
}
function install(handle) {
  if (!validHandle(handle)) throw Error('Pass your AC handle after install.');
  if (!existsSync(configFile)) save(configFile, JSON.stringify({ handle }) + '\n');
  const quote = s => '"' + s.replaceAll('%', '%%').replaceAll('$', '$$').replaceAll('"', '\\"') + '"';
  const unit = join(homedir(), '.config/systemd/user', service);
  save(unit, `[Unit]
Description=Show my Rax session in Discord
After=network-online.target

[Service]
ExecStart=${quote(realpathSync(process.execPath))} ${quote(join(import.meta.dirname, 'presence.mjs'))}
Restart=on-failure
RestartSec=30
NoNewPrivileges=true
UMask=0077

[Install]
WantedBy=default.target
`);
  system('daemon-reload');
  if (settings().application) system('enable', '--now', service);
}

async function setup() {
  if (!process.stdin.isTTY || !process.stdout.isTTY) throw Error('Run setup in your own terminal.');
  let hidden = false;
  const output = new Writable({ write(chunk, _, done) {
    if (!hidden) process.stdout.write(chunk);
    done();
  } });
  const rl = createInterface({ input: process.stdin, output, terminal: true, historySize: 0 });
  rl.on('SIGINT', () => { rl.close(); process.exit(130); });
  const ask = async text => (await rl.question(text)).trim();
  try {
    const current = settings();
    const handle = current.handle || (await ask('AC handle: ')).replace(/^@/, '').toLowerCase();
    if (!validHandle(handle)) throw Error('Invalid handle.');
    console.log('Create an application called Rax at https://discord.com/developers/applications');
    console.log('Discord will show Playing Rax when @' + handle + ' has a body in the public world, including on other devices.');
    const application = (await ask('Application ID' + (current.application ? ' [Enter keeps current]' : '') + ': ')) || current.application;
    if (!snowflake(application)) throw Error('Invalid application ID.');
    save(configFile, JSON.stringify({ handle, application }) + '\n');
    system('enable', service);
    system('restart', service);
    console.log('Presence enabled. Invite the bot with View Channel and Send Messages:');
    console.log('https://discord.com/oauth2/authorize?client_id=' + application + '&scope=bot&permissions=3072');
    const channel = await ask('Announcement channel ID [Enter skips bot setup]: ');
    if (!channel) return;
    if (!snowflake(channel)) throw Error('Invalid channel ID.');
    const file = vaultPath('discord/.env');
    const prior = resolveCredentials('rax-discord');
    if (prior.state === 'locked' || existsSync(file + '.gpg')) throw Error('Unlock and update the encrypted Discord vault entry separately.');
    if (existsSync(file) && (await ask('Replace discord/.env in the vault? [y/N] ')).toLowerCase() !== 'y') return;
    process.stdout.write('Bot token (hidden): ');
    hidden = true;
    const token = await ask('');
    hidden = false;
    console.log();
    if (!/^[a-zA-Z0-9._-]{24,256}$/.test(token)) throw Error('Invalid bot token format.');
    const bot = await discord('users/@me', token);
    if (!bot.bot || bot.id !== application) throw Error('Use the bot token from the same Rax application.');
    const target = await discord('channels/' + channel, token);
    if (target.id !== channel || !target.guild_id || ![0,5].includes(target.type)) throw Error('Choose a server text or announcement channel.');
    save(file, 'RAX_DISCORD_BOT_TOKEN=' + token + '\nRAX_DISCORD_CHANNEL_ID=' + channel + '\n');
    console.log('Channel verified. No message sent.');
  } finally { rl.close(); }
}

try {
  const [command = 'status', handle] = process.argv.slice(2);
  if (command === 'install') install(handle);
  else if (command === 'setup') await setup();
  else if (command === 'off') system('disable', '--now', service);
  else if (command === 'on') {
    if (!settings().application) throw Error('Run rax-discord setup first.');
    system('enable', '--now', service);
  } else if (command === 'status' || command === 'preview') {
    const name = command === 'status' ? 'rax_discord_status' : 'rax_discord_announce';
    const { result } = await handler()({ id: 1, method: 'tools/call', params: { name } });
    console.log(result.content[0].text);
    console.log('Discord desktop socket ' + (socketPath() ? 'found' : 'absent'));
    if (result.isError) process.exitCode = 1;
  } else throw Error('Use setup, status, preview, on or off.');
} catch (err) {
  console.error(err.message);
  process.exitCode = 1;
}
