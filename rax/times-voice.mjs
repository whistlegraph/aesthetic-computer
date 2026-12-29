// Jeffrey reads the factors in cloth order and the product on either pad.
import { plan } from './voice.mjs';

const factors = Array.from({ length: 12 }, (_, i) => String(i + 1));
export const NEXT_LEAD = 140; // ms between the answer and the next call

export function productClips(n) {
  const ids = [];
  if (n >= 100) { ids.push('100'); n -= 100; }
  if (n >= 20) { ids.push(String(n - n % 10)); n %= 10; }
  if (n) ids.push(String(n));
  return ids;
}

const answer = n => ['the-answer-is', ...productClips(n)];
const quick = ids => ids.map(id => 'quick-' + id);

function line(t, kind) {
  if (kind === 'miss') return answer(t.said.sum);
  if (kind === 'finish') return ['tower-top'];
  if (kind === 'start') return ['times-tower'];
  const [a, b] = t.ask.line.split('×');
  return [a, 'times', b];
}

// Two lines have to fit between landings. Leave the question at its usual
// pace when there's time. The shorter takes keep the original pitches.
export function rightCalls(n, question, clips) {
  const result = quick(answer(n));
  const ms = ids => plan(ids.map(id => clips[id]), { now: 0, when: 'now' }).at(-1).end;
  if (!result.every(id => clips[id])) return [answer(n), question]; // older cached manifest
  return [result, ms(result) + ms(question) <= 2550 ? question : quick(question)];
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
    // The room has already replaced t.ask at a successful landing. Only
    // confirm a question we actually saw, once, on this run.
    const solved = current?.kind === 'ask' && current.seed === t.seed && t.right === current.right + 1 &&
      (said?.kind === 'right' || kind === 'finish') ? current.product : null;
    if (current) voice.drop();
    const cue = current = { seed: t.seed, turn: t.turn, kind, right: t.right, product: t.ask?.n };
    const ids = line(t, kind);
    voice.load().then(({ clips }) => {
      if (current !== cue) return; // left, muted or moved on during the fetch
      if (solved) {
        const [result, next] = kind === 'finish' ? [answer(solved), ids] : rightCalls(solved, ids, clips);
        // Queue the follow-up only once the product starts, even if one
        // of its recordings finishes loading after the next question.
        voice.say(result, { when: 'now', ttl: 800, said: () => queueMicrotask(() => {
          if (current === cue) voice.say(next, { when: 'now', lead: NEXT_LEAD, priority: 0 });
        }) });
        voice.warm(next);
      } else voice.say(ids, { when: 'now', ttl: 800 });
      if (!warmed) {
        warmed = true;
        const words = [...factors, 'times', 'the-answer-is'];
        voice.warm([...words, ...quick(words)]);
      }
      if (kind === 'ask') {
        const words = productClips(t.ask.n);
        voice.warm([...words, ...quick(words)]);
      }
    });
  };
}
