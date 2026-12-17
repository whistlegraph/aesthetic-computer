// One short line in the existing connection strip. The status mirror gets
// the same message without a changing number on every second.
const soon = (text, seconds) => ({
  text: text + ' in ' + seconds + 's', spoken: text + ' soon', color: 0xffdb99,
});
const info = text => ({text, color:0x8fd3ff});

export function releaseNotice({now, stopAt, keeping, joining, joinUntil, resumedUntil, outcome, waitingUntil, reloadAt, playing}) {
  if (stopAt) {
    if (now >= stopAt) return info('Reconnecting after update');
    const pause = soon(keeping ? 'Game pauses' : 'Rax restarts', Math.ceil((stopAt-now)/1000));
    const next = keeping ? 'Rejoining automatically' : 'Reconnecting automatically';
    return {...pause, text:pause.text+' · '+next, spoken:pause.spoken+'. '+next+'.'};
  }
  if (joining) {
    const spoken = 'Rejoining game';
    return joinUntil > now ? {...info(spoken+' · Up to '+Math.ceil((joinUntil-now)/1000)+'s'), spoken} : info(spoken);
  }
  if (reloadAt > now && !playing) return soon('Page refresh', Math.ceil((reloadAt-now)/1000));
  if (resumedUntil > now) {
    if (outcome === 'connected') return info('Reconnected');
    if (outcome === 'unavailable') return {text:'Reconnected · Game could not resume',color:0xffdb99};
    return {text:'Game resumed',color:0x8fffd4};
  }
  if (waitingUntil > now) return info('Update ready · Refresh waits for a break');
  return null;
}
