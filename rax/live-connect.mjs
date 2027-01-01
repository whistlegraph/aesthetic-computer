// 🎚️ A channel's sign-in, from the game. The popup is the service's own
// page; what comes back is a one-time code for the relay, never a token.
const app = '1239696844916218'; // the whistlegraph Meta app (public id)
const scope = 'pages_show_list,pages_read_engagement,instagram_basic,instagram_content_publish';
const pages = ['https://aesthetic.computer/rax/live-connect', 'https://rax.ac/live-connect'];

export function liveConnect(channel) {
  if (channel !== 'instagram') return null;
  const page = new URL('./live-connect', import.meta.url).href;
  if (!pages.includes(page)) return null;
  const state = crypto.randomUUID().replaceAll('-', '');
  const url = 'https://www.facebook.com/v27.0/dialog/oauth?' + new URLSearchParams({
    client_id: app, redirect_uri: page, response_type: 'code', scope, state });
  const popup = window.open(url, 'rax-live-connect', 'popup,width=560,height=760');
  return new Promise(resolve => {
    let channelPipe;
    const done = grant => {
      clearInterval(watch); clearTimeout(limit);
      removeEventListener('message', heard);
      channelPipe?.close();
      resolve(grant);
    };
    const take = message => {
      if (message?.state !== state) return;
      done(typeof message.code === 'string' && /^[A-Za-z0-9_-]{20,800}$/.test(message.code)
        ? { code: message.code, page } : null);
    };
    const heard = e => { if (e.origin === location.origin) take(e.data?.raxLiveConnect); };
    addEventListener('message', heard);
    try { channelPipe = new BroadcastChannel('rax-live-connect'); channelPipe.onmessage = e => take(e.data); } catch {}
    // A closed popup with no code is a no. (Where the popup opened in another
    // app, `popup` is null and only the time limit ends the wait.)
    const watch = setInterval(() => { if (popup?.closed) setTimeout(() => done(null), 1500); }, 1000);
    const limit = setTimeout(() => done(null), 290000);
  });
}
