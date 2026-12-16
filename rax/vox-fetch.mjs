// Open the room's HTTP request while the speaker's voice is being made.
// The original CDN link still works for old servers, satellites and replays.
export function voiceAhead(socket, id, origin = location.origin) {
  if (typeof id !== 'string' || !/^[a-f0-9-]{36}$/.test(id)) return null;
  const url = new URL('vox/' + id, socket);
  url.protocol = url.protocol === 'wss:' ? 'https:' : 'http:';
  if (url.origin !== origin) return null;
  const controller = new AbortController();
  const bytes = fetch(url, { signal:controller.signal, redirect:'error' })
    .then(r => r.ok ? r.arrayBuffer() : null).catch(() => null);
  return async () => {
    // The word table is here. Don't let a stalled transfer block the CDN.
    const timer = setTimeout(() => controller.abort(), 700);
    try { return await bytes; } finally { clearTimeout(timer); }
  };
}

export async function decodeVoice(context, url, ahead) {
  const bytes = await ahead?.();
  if (bytes?.byteLength) {
    try { return await context.decodeAudioData(bytes); } catch { /* Try the original MP3. */ }
  }
  const response = await fetch(url);
  if (!response.ok) throw new Error('voice ' + response.status);
  return context.decodeAudioData(await response.arrayBuffer());
}
