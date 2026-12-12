import {createInterface} from 'node:readline/promises';
import {isOffline} from './account-access.mjs';
import {nativeTerminalPhase} from './native-terminal.mjs';
import {LETTERHEAD_FRAME_MS, keyRGB, tileCells, tilePixels} from './mascot.mjs';
import {engineBrand} from './brand.mjs';
import {terminalTruecolor} from './contrast.mjs';
import {currentVersion} from './updates.mjs';
import {qrBlock} from './qr.mjs';
import {INKS, MASTHEAD, TITLE_DOT, TITLE_MARK, currentMasthead, subtitle, wordmark, footnote} from './masthead.mjs';

// The door: the first thing a new person sees after the installer, and what
// greets anyone signed out. The letterhead donkey, the masthead (aesel.app's
// name and slogan, from masthead.mjs: the cached copy, or the site's if the
// fetch tui.mjs starts lands before the door is drawn), then one plain
// action for where they stand. Enter does the obvious thing in each state —
// signs in, tries again — and with an account but no handle yet, the prompt
// takes the name itself. /login, /handle NAME, /retry and /quit still work.
// On a machine with no browser (AC OS) nobody presses anything: the sign-in
// code for a phone is on the door as it opens, and a scan walks through it.

// Colours: aesel.app's, at the TUI's rule for terminals without 24-bit colour
// (render.mjs cube: the nearest xterm-256 entry).
const LEVELS = [0, 95, 135, 175, 215, 255];
const nearest = value => LEVELS.reduce((best, level, index) => Math.abs(level - value) < Math.abs(LEVELS[best] - value) ? index : best, 0);
const cube = rgb => { const [r, g, b] = rgb.map(nearest); return 16 + 36 * r + 6 * g + b; };

export function gateLook({color = false, truecolor = false} = {}) {
  const fg = rgb => !color ? '' : truecolor ? `\x1b[38;2;${rgb.join(';')}m` : `\x1b[38;5;${cube(rgb)}m`;
  const bg = rgb => !color ? '' : !rgb ? '\x1b[49m' : truecolor ? `\x1b[48;2;${rgb.join(';')}m` : `\x1b[48;5;${cube(rgb)}m`;
  const off = color ? '\x1b[0m' : '', bold = color ? '\x1b[1m' : '', dim = color ? '\x1b[2m' : '';
  const tone = (name, text) => `${fg(INKS[name])}${text}${off}`;
  // A key to press, as a keycap: dark on the pink, padded. Plain without colour.
  const key = text => color ? `${bold}${bg(INKS.pink)}${fg([34, 27, 43])} ${text} ${off}` : text;
  // In a column of keys the caps would touch and run into one pink bar, so a
  // table names its keys in bold pink instead.
  const mark = text => `${bold}${tone('pink', text)}`;
  const faint = text => `${dim}${text}${off}`;
  // Aesthetic.Computer, its dot in the TUI's orange, as the TUI titles it.
  const ac = `Aesthetic${tone('orange', '.')}Computer`;
  // The donkey as rows of cells: at rest (TILE), or a frame of him playing.
  const draw = grid => tileCells(grid).map(row => row.map(({glyph, ink, under}) =>
    ink ? `${bg(under && keyRGB(under))}${fg(keyRGB(ink))}${glyph}` : `${bg(null)} `).join('') + off);
  const donkey = draw();
  // An engine by its mark and in its maker's colours (brand.mjs), as the TUI names it.
  const brand = (id, name) => {
    const b = engineBrand(id);
    if (!b || !color) return b?.mark ? `${b.mark} ${name}` : name;
    return `${b.mark ? `${b.mark} ` : ''}${b.chip ? `${bg([0, 0, 0])}${fg([255, 255, 255])}` : fg(b.ink)}${name}${off}`;
  };
  // The sharing agreement as the door words it: signing in is the agreement,
  // so "By continuing you agree that" reads "Signing in agrees that", and the
  // rest is the disclosure's own words (required-sharing.mjs), in gray, above
  // the keys that act on it. Choosing an engine of one's own agrees to nothing.
  const terms = text => {
    const words = text.replace(/^By continuing you agree that /, 'Signing in agrees that ').split(/\s+/);
    const lines = [''];
    for (const word of words) {
      if (lines.at(-1) && lines.at(-1).length + word.length + 1 > 70) lines.push('');
      lines[lines.length - 1] += (lines.at(-1) ? ' ' : '') + word;
    }
    return lines.map(line => `  ${faint(line)}\n`).join('') + '\n';
  };
  return {
    key, faint, color,
    // He plays on the door as on the welcome screen: the set on, ears, tail and legs.
    frame: ms => draw(tilePixels(ms, 'tv')),
    letterhead(version, masthead = MASTHEAD) {
      const {slogan, ink} = masthead;
      const note = footnote(masthead);
      // The same sign the thread letterhead hangs: `✦ AE5EL · Terminal User Interface · v1.2.3`.
      const side = ['', `${tone('pink', TITLE_MARK)} ${bold}${tone(ink.title, wordmark(masthead))}${off}${faint(TITLE_DOT)}${subtitle(masthead, tone)}${version ? faint(`${TITLE_DOT}v${version}`) : ''}`,
        slogan.replace('*', tone('pink', '*')), note && faint(note), ''];
      return `\n${donkey.map((row, i) => `  ${row}${side[i] ? `   ${side[i]}` : ''}`.trimEnd()).join('\n')}\n\n`;
    },
    // What stands between them and Aesel, and the keys that move it. With
    // engines on this computer (local-engines.mjs) the choice is a table: the
    // @handle and its allowance first, then each engine their own sign-in or
    // key pays for, by number, none of which needs an account.
    explain(state, error, engines = [], disclosure = '', phone = false) {
      if (state === 'handle') return `  ${tone('green', '✓')} Signed in. Last step: pick your @handle, your name on ${ac}.\n`
        + `    ${faint('Letters and digits, joined by single dots or underscores; 16 at most.')}\n\n`;
      const lead = state === 'offline' ? `  ${tone('red', '✗')} ${error.message}\n    ${faint('Signing in needs the network.')}\n\n`
        : state === 'unverified' ? `  ${tone('red', '✗')} ${error.message}\n\n`
        : `  Sign in with your ${ac} @handle to start${engines.length ? ', or use an engine already here' : ''}.\n  ${faint('New here? The same page makes you one.')}\n\n`;
      const agreement = disclosure && state !== 'offline' ? terms(disclosure) : '';
      const enter = state === 'offline' ? 'try again' : phone ? 'sign in with your phone' : 'sign in, in your browser';
      // The code is already on the door (phone === 'shown'): nothing to press for it.
      const scanning = phone === 'shown' && state !== 'offline';
      if (!engines.length) return scanning ? `${lead}${agreement}` : `${lead}${agreement}  ${key('Enter')} ${enter}    ${key('q')} quit\n`
        + `  ${faint('Or bring your own engine: Claude Code, Codex, or an OPENROUTER_API_KEY.')}\n`;
      const row = (name, plain, label, what) => `  ${mark(name)}${' '.repeat(7 - name.length)}${label}${what ? ' '.repeat(Math.max(1, 20 - plain.length)) + faint(what) : ''}\n`;
      return lead + agreement + (scanning ? row('scan', 'Aesthetic.Computer', ac, 'the code below · a free daily allowance') : row('Enter', 'Aesthetic.Computer', ac, state === 'offline' ? 'try again · a free daily allowance' : 'sign in · a free daily allowance'))
        + engines.map((engine, i) => row(String(i + 1), `${engineBrand(engine.id)?.mark ? `${engineBrand(engine.id).mark} ` : ''}${engine.name}`, brand(engine.id, engine.name), `${engine.how} · ${engine.pays || (/key/.test(engine.how) ? 'your key pays' : 'your plan pays')}`)).join('')
        + row('q', 'quit', 'quit', '');
    },
    prompt: state => state === 'handle' ? `  ${tone('pink', '@')}` : `  ${tone('pink', '›')} `,
    // No browser here: the sign-in link as a QR code for a phone, and the
    // page and code to type for anyone who cannot scan it.
    scan: ({url, code, page}) => {
      let block = '';
      try { block = qrBlock(url).lines.map(line => `    ${line}\n`).join(''); } catch {}
      const where = String(page || url).replace(/^https?:\/\//, '').replace(/\?.*$/, '');
      return `\n  Scan with your phone to sign in:\n\n${block}\n`
        + `  ${block ? 'Or open' : 'Open'} ${bold}${where}${off}${code ? ` and enter ${bold}${tone('pink', code)}${off}` : ''}\n`
        + `  ${faint('Waiting for your phone…')}\n`;
    },
    opening: url => `\n  Opening your browser to sign in. If it does not open, this link works anywhere:\n  ${faint(url)}\n  ${faint('Waiting for the browser…')}\n`,
    done: text => `  ${tone('green', '✓')} ${text}\n`,
    problem: text => `  ${tone('red', '✗')} ${text}\n`,
    // Under a code that is already waiting: the only keys left.
    scanKeys: (engines = []) => `  ${faint(engines.length ? 'A number picks an engine instead · q quits' : 'q quits')}\n`,
    hint: (state, engines = []) => `  ${faint(state === 'handle' ? 'Type the handle you want, or q to quit.' : engines.length ? 'Press Enter, a number, or q to quit.' : 'Press Enter, or q to quit.')}\n`,
  };
}

// Where the account stands, from what requireAccount threw.
export function gateState(error) {
  if (isOffline(error)) return 'offline';
  if (error?.code === 'no-handle' || /handle/i.test(error?.message || '')) return 'handle';
  if (error?.code === 'account-unverified' || error?.status) return 'unverified';
  return 'sign-in';
}

// Finish account setup before constructing a workspace or starting any engine.
// Offline is not signed out: an account that already holds a handle boots on
// the cached one and is checked again when the network answers.
//
// Resolves true when signed in with a handle, false to quit, or
// {backend} when the person picked one of `engines` (local-engines.mjs, an
// array or a promise of one) and goes on without an account.
//
// With a `disclosure` (the required sharing's sentence) the door shows it over
// the keys, and a sign-in started here is the agreement to it: `agree` is
// called once the account is ready, so the separate question never comes up.
export async function requireAccountEntry(session, {input=process.stdin, output=process.stdout, question, env=process.env, version, masthead, engines=[], disclosure='', agree}={}) {
  let terminal;
  const ask = question || (async prompt => {
    terminal ||= createInterface({input,output});
    nativeTerminalPhase('gate');
    return terminal.question(prompt);
  });
  const look = gateLook({color: !!output.isTTY && !env.NO_COLOR && env.TERM !== 'dumb', truecolor: terminalTruecolor(env)});
  const phone = !!session.device && typeof session.loginDevice === 'function';
  let greeted = false;
  let found = null;
  let agreed = false;
  // The phone's code goes up with the door, once; if that sign-in fails or
  // runs out, the door falls back to Enter starting another.
  let autoScan = phone;
  let scan = null;
  // Lines from the donkey's top row down to where the cursor is, once he is
  // printed here (not when the installer drew him): every write below him
  // goes through put, so the count stays true.
  let below = -1;
  const put = text => { output.write(text); if (below >= 0) below += (String(text).match(/\n/g) || []).length; };
  // While the door waits for a key he plays: each frame goes up to his rows,
  // redraws his seventeen columns (the words beside him stay), and comes back.
  // Only where nothing he stands on can wrap or scroll away.
  const playing = () => {
    if (below < 0 || !look.color || !output.isTTY || (output.columns || 0) < 80 || below + 2 > (output.rows || 0)) return null;
    const started = Date.now();
    const timer = setInterval(() => {
      const rows = look.frame(Date.now() - started);
      output.write(`\x1b7\x1b[${below}A\r${rows.map(row => `  ${row}`).join('\x1b[1B\r')}\x1b8`);
    }, LETTERHEAD_FRAME_MS);
    timer.unref?.();
    return timer;
  };
  const claim = async name => {
    const handle = await session.claimHandle(name);
    put(look.done(`@${String(handle || name).trim().replace(/^@/, '')} is yours.`));
  };
  try {
    for (;;) {
      let state;
      try {
        await session.requireAccount();
        if (agreed && agree) await Promise.resolve(agree()).catch(() => {});
        if (greeted) output.write(look.done(session.handle ? `Opening Aesel as @${session.handle}…` : 'Opening Aesel…'));
        return true;
      } catch (error) {
        state = gateState(error);
        if (state === 'offline' && session.handle) {
          output.write(`offline · continuing as @${session.handle}\n`);
          return true;
        }
        if (!question && (!input.isTTY || !output.isTTY)) throw new Error('Open Aesel in a terminal to sign in and claim an AC handle.');
        // Opened by the installer, whose donkey is still on screen just above.
        if (!greeted) {
          if (env.AESEL_GREETED) output.write('\n');
          else { output.write('\n'); below = 0; put(look.letterhead(version ?? currentVersion(), masthead ?? currentMasthead()).slice(1)); }
          greeted = true;
        }
        found ??= state === 'handle' ? [] : await Promise.resolve(engines).catch(() => []);
        if (autoScan && (state === 'sign-in' || state === 'unverified')) {
          autoScan = false;
          const stop = new AbortController();
          let coded;
          const code = new Promise(resolve => { coded = resolve; });
          const done = session.loginDevice({signal: stop.signal, onCode: coded}).then(handle => ({handle}), failure => ({failure}));
          const first = await Promise.race([code, done]);
          // undefined: the account service has no device link; Enter and the browser it is.
          if (first?.url) scan = {stop, done, shown: first};
          else if (first?.failure) { put(look.explain(state, error, found, disclosure, phone)); put(look.problem(first.failure.message)); put('\n'); continue; }
          else if (first && 'handle' in first && first.handle !== undefined) { agreed = !!disclosure; continue; }
        }
        put(look.explain(state, error, found, disclosure, scan ? 'shown' : phone));
        if (scan) { put(look.scan(scan.shown)); put(look.scanKeys(found)); }
      }
      let answer;
      const timer = playing();
      try {
        if (scan) {
          // The phone or the keyboard, whichever comes first.
          const waiting = scan;
          const first = await Promise.race([ask(look.prompt(state)).then(text => ({text})), waiting.done]);
          if (!('text' in first)) {
            scan = null;
            terminal?.close(); terminal = undefined; // the question still open is dropped
            put('\n');
            if (first.failure) put(look.problem(first.failure.message));
            else agreed = !!disclosure;
            put('\n');
            continue;
          }
          answer = first.text.trim();
          const engineNow = /^\d+$/.test(answer) && found?.[Number(answer) - 1];
          if (!engineNow && !['/quit', '/exit', 'q'].includes(answer)) { if (below >= 0) below += 1; put(look.scanKeys(found)); continue; }
          waiting.stop.abort();
          scan = null;
        } else answer = (await ask(look.prompt(state))).trim();
      }
      catch (error) { if (error?.name === 'AbortError') { output.write('\n'); return false; } throw error; }
      finally { clearInterval(timer); }
      // Enter took the cursor a line down.
      if (below >= 0) below += 1;
      if (['/quit','/exit','q'].includes(answer)) return false;
      const engine = state !== 'handle' && /^\d+$/.test(answer) ? found?.[Number(answer) - 1] : null;
      if (engine) { put(look.done(`Opening Aesel on ${engine.name}, no account needed.`)); return {backend: engine.id}; }
      try {
        if (answer === '/login' || (!answer && (state === 'sign-in' || state === 'unverified'))) {
          // undefined: the account service has no device link, so the browser it is.
          const handle = phone ? await session.loginDevice({onCode: shown => put(look.scan(shown))}) : undefined;
          if (handle === undefined) await session.login({onUrl:url=>put(look.opening(url))});
          agreed = !!disclosure;
        }
        else if (answer.startsWith('/handle ')) await claim(answer.slice(8));
        else if (state === 'handle' && answer && !answer.startsWith('/')) await claim(answer);
        else if (answer !== '/retry' && answer !== '') put(look.hint(state, found || []));
        else if (state === 'handle') put(look.hint(state));
      } catch (error) { put(look.problem(error.message)); }
      put('\n');
    }
  } finally { terminal?.close(); nativeTerminalPhase('boot'); }
}
