// Count only two labelled openings per test. Keep one sequence per page,
// across reconnects. Old unlabelled ads never acquire a test attribution.
export function openingAudience(win, startAudience, opts) {
  let slot, take, profile = 'unknown';
  const enabled = () => !win.acVisitTrackingDisabled && !win.acAutomation &&
    !win.acPACK_MODE && !win.raxRig && !win.navigator.globalPrivacyControl &&
    win.navigator.doNotTrack !== '1' && win.doNotTrack !== '1';
  try {
    const url = win.location;
    const q = new URLSearchParams(url.search);
    if (win === win.top && url.origin === 'https://rax.ac' && url.pathname === '/' &&
        ['utm_source','utm_medium','utm_campaign','utm_content'].every(k => q.getAll(k).length === 1) &&
        q.get('utm_source') === 'meta' && q.get('utm_medium') === 'paid_social' &&
        /^opening-[1-8]$/.test(q.get('utm_campaign')) && ['control','first'].includes(q.get('utm_content')) &&
        !q.has('film') && !q.has('ac-automation') && enabled()) {
      take = q.get('utm_content');
      slot = Number(q.get('utm_campaign').slice(-1));
      // Only the presence of an existing game save. Never read its value.
      profile = Object.hasOwn(win.localStorage, 'rax-owner') ? 'known' : 'fresh';
    }
  } catch {}
  if (!take) return startAudience(win, opts);
  let progress = 0, original;
  function count(step) {
    if (['open', 'input', 'jump'][progress] !== step || !enabled()) return;
    const socket = opts.socket();
    if (!socket || (original && original !== socket)) return;
    original = socket;
    if (opts.send({type:'entry-milestone', version:1, slot, take, profile, step})) progress++;
  }
  // Delegate focus, bot and trusted-input checks to the game's audience code.
  const sample = startAudience(win, {...opts, send(event) {
    if (!opts.send(event)) return false;
    count('open');
    if (event.interacted) count('input');
    return true;
  }});
  sample.jump = () => {
    if (progress === 2 && opts.open() && win.document.visibilityState === 'visible' &&
        win.document.hasFocus()) count('jump');
  };
  return sample;
}
