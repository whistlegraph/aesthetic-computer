import { fileURLToPath } from 'node:url';
import { resolve } from 'node:path';
import { serveStdio } from '../http-front.mjs';
import { resolveCredentials } from '../../vault/credentials.mjs';
import { settings, game, playing, snowflake } from './rax.mjs';

const tools = [
  { name: 'rax_discord_status', description: 'Check Rax play and Discord configuration without sending a message.',
    inputSchema: { type: 'object', properties: {}, additionalProperties: false },
    annotations: { readOnlyHint: true, openWorldHint: true } },
  { name: 'rax_discord_announce', description: 'Preview an invitation to join the configured player in Rax. Send only on explicit user request. Only the configured Discord channel is reachable.',
    inputSchema: { type: 'object', properties: { send: { type: 'boolean', default: false } }, additionalProperties: false },
    annotations: { readOnlyHint: false, destructiveHint: false, openWorldHint: true } },
];

export async function discord(path, token, body, request = fetch) {
  const response = await request('https://discord.com/api/v10/' + path, {
    method: body ? 'POST' : 'GET', redirect: 'error', signal: AbortSignal.timeout(8000),
    headers: { Authorization: 'Bot ' + token, 'Content-Type': 'application/json' },
    ...(body ? { body: JSON.stringify(body) } : {}),
  });
  if (!response.ok) throw Error('Discord HTTP ' + response.status + '. Check the bot, channel permissions and rate limits.');
  return response.json();
}

export function handler({ config = settings, live = playing, credentials = () => resolveCredentials('rax-discord'),
  request = fetch, now = Date.now } = {}) {
  return async ({ id, method, params }) => {
    if (id == null) return null;
    const reply = result => ({ jsonrpc: '2.0', id, result });
    const message = (value, isError = false) => reply({ isError, content: [{ type: 'text', text: JSON.stringify(value) }] });
    if (method === 'initialize') return reply({ protocolVersion: '2024-11-05', capabilities: { tools: {} },
      serverInfo: { name: 'rax-discord', version: '1.0.0' } });
    if (method === 'tools/list') return reply({ tools });
    if (method === 'ping') return reply({});
    if (method !== 'tools/call') return { jsonrpc: '2.0', id, error: { code: -32601, message: 'Method not found' } };
    const tool = tools.find(t => t.name === params?.name);
    const args = params?.arguments ?? {};
    if (!tool || typeof args !== 'object' || Array.isArray(args) ||
        Object.keys(args).some(k => !Object.hasOwn(tool.inputSchema.properties, k) || typeof args[k] !== 'boolean')) {
      return message('Unknown tool or invalid arguments.', true);
    }
    try {
      const { handle, application } = config();
      if (!handle) return message('Run rax-discord setup first.', true);
      const bot = credentials();
      const channel = bot.values?.RAX_DISCORD_CHANNEL_ID;
      const ready = bot.state === 'ready' && snowflake(channel);
      const active = await live(handle).catch(() => null);
      if (tool.name === 'rax_discord_status') return message({ handle, playing: active,
        presenceConfigured: !!application, botConfigured: ready, ...(ready && { channel }) });
      const content = '@' + handle + ' is playing Rax. Join in ' + game;
      if (args.send !== true) return message({ preview: content, playing: active, botConfigured: ready, sent: false });
      if (!ready) return message('Run rax-discord setup to connect a bot and channel.', true);
      if (active !== true) return message('No current Rax session confirmed. Nothing sent.', true);
      const posted = await discord('channels/' + channel + '/messages', bot.values.RAX_DISCORD_BOT_TOKEN,
        { content, allowed_mentions: { parse: [] }, enforce_nonce: true,
          nonce: 'rax-' + Math.floor(now() / 120000) }, request);
      if (!snowflake(posted?.id)) return message('Discord did not confirm delivery. Check the channel before retrying.', true);
      return message({ sent: true, channel, messageId: posted.id });
    } catch (error) {
      return message(/^Discord HTTP \d{3}\./.test(error.message) ? error.message : 'Request failed. Check configuration or connection before retrying.', true);
    }
  };
}

if (resolve(process.argv[1] || '') === fileURLToPath(import.meta.url)) {
  serveStdio({ handleMessage: handler(), banner: 'Rax Discord MCP' });
}
