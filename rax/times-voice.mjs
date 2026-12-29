// Times Tower uses the same recorded Jeffrey as voice.mjs. A sum is three
// clips, in the order on the cloth. Only a miss calls for its product.
const factors = Array.from({ length: 12 }, (_, i) => String(i + 1));

export function productClips(n) {
  const ids = [];
  if (n >= 100) { ids.push('100'); n -= 100; }
  if (n >= 20) { ids.push(String(n - n % 10)); n %= 10; }
  if (n) ids.push(String(n));
  return ids;
}

function line(t, kind) {
  if (kind === 'miss') return ['the-answer-is', ...productClips(t.said.sum)];
  if (kind === 'finish') return ['tower-top'];
  if (kind === 'start') return ['times-tower'];
  const [a, b] = t.ask.line.split('×');
  return [a, 'times', b];
}

// One local speaker follows the room's confirmed question. A bounce on
// bare cloth increments calls but keeps the same turn. On a wrong pad the
// room has already dealt the next question for the return from the shop.
export function towerAnnouncer(voice) {
  let current = null, warmed = false;
  return function update(t) {
    const said = t?.said;
    const kind = !t ? null : said?.kind === 'finish' ? 'finish'
      : said?.kind === 'miss' && said.drop ? 'miss'
      : t.fall != null ? null : t.ask ? 'ask' : 'start';
    if (!kind) {
      if (current) voice.drop();
      current = null;
      return;
    }
    if (current?.seed === t.seed && current.turn === t.turn && current.kind === kind) return;
    if (current) voice.drop();
    const cue = current = { seed: t.seed, turn: t.turn, kind };
    const ids = line(t, kind);
    voice.load().then(() => {
      if (current !== cue) return; // left, muted or moved on during the fetch
      voice.say(ids, { when: 'now', ttl: 800 });
      if (!warmed) {
        warmed = true;
        voice.warm([...factors, 'times', 'the-answer-is']);
      }
      if (kind === 'ask') voice.warm(productClips(t.ask.n));
    });
  };
}
