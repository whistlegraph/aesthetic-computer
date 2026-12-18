// Each cartridge carries one sound reel. Captions use the same script even
// if the player is muted or only supports the original tone API.
export const scripts = {
  cop: [
    'Last train out!', 'Drones on my line', 'I see green!', 'No brakes!',
    'One last bridge', 'We made it home', 'End of the line', 'All clear ahead!',
  ],
  'floss-boss': [
    'My tooth aches!', 'They dug a tunnel', 'I feel a breeze', 'Down to the root!',
    'Here comes sugar', 'I can bite again!', 'Soup for a week', 'Solid gold smile!',
  ],
  'egg-moon': [
    'The sun cracked!', 'Catch those yolks', 'It glows again!', 'Losing daylight!',
    'Light the fuse!', 'We have sunrise!', 'An endless night', 'Two suns today!',
  ],
  'sock-hop': [
    'Lost on the ice!', 'Follow the pairs', 'I see the lodge!', 'A whiteout!',
    'Race the snow!', 'Warm toes at last', 'Frozen solid!', 'Hot cocoa for all',
  ],
  croak: [
    'The pond is mute', 'Feed my choir!', 'I hear the bass!', 'Still too quiet!',
    'Cue the solo!', 'The bog sings!', 'Just crickets', 'A full chorus!',
  ],
  'ghost-post': [
    'Mail for the dead', 'One letter moves', 'It knows my name', 'It bit my thumb!',
    'The postmaster!', 'A note from Mum!', 'Return to sender', 'Love forever',
  ],
  'cow-tow': [
    'My herd is gone!', 'Cut those beams!', 'Bells on the hill', 'They took Daisy!',
    'Open the gate!', 'Back in the barn', 'Milk on Mars', 'Count every hoof!',
  ],
};
export const sounds = ['fire','contact','hit','miss','danger'];
export const slotSeconds = 2;
export const effectSeconds = .5;

// Hold a branch through its caption even if the next shot changes the score.
export function chapter(g) {
  if (g.mode==='ready' || g.mode==='board') return -1;
  if (g.mode==='finish') return g.hits===24 ? 7 : g.hits>=18 ? 5 : 6;
  if (g.mode==='win') return g.misses===0 ? 7 : 5;
  if (g.mode==='lose') return 6;
  if (g.frame>=1920 || g.frame%480>=120) return -1;
  return g.frame<480 ? 0 : g.frame<960 ? 1 : g.frame<1440 ? (g.ahead ? 2 : 3) : 4;
}
export function caption(g) {
  return scripts[g.slug][chapter(g)] || '';
}
export function radio(api, g) {
  const i=chapter(g);
  if (i<0 || (g.mode==='ride' && g.frame%480!==0)) return;
  const sample=api.sample || globalThis.oskieSample;
  sample?.('radio.mp3',i*slotSeconds,slotSeconds,.66);
}
export function effect(api, name) {
  const i=sounds.indexOf(name);
  const sample=api.sample || globalThis.oskieSample;
  if (i>=0) sample?.('radio.mp3',8*slotSeconds+i*effectSeconds,effectSeconds,.31);
}
