// On a direct visit the game owns the page. Give the real AC prompt the
// foreground without replacing the canvas, audio context or room socket.
// 🔬 One density for the game and the prompt over it (2026-12-14, @jeffrey:
// "make sure our prompt and rax dpy / density never goes out of sync with one
// another!"). This page keeps it (`density`, in rax.ac's own storage: the
// prompt's page is another site's and keeps nothing here). The prompt loads
// at it, hears it with every word sent down, and says a change of its own
// back up (`setDensity`); a grid laid at another density is a stale one.
// In Steam the launcher owns the menu. The game may ask to open it, but
// only input inside that isolated menu can select an action.
export const exitTarget = globalThis.raxSteam === true ? 'menu' : 'prompt';

// Start the cross-site frame while the world modules are loading. The game
// takes over this same frame, including a grid measured before it arrived.
let pageLayer;
// The standalone development server serves the game but may have no AC
// Prompt. A loaded iframe can just be a 404. Wait for Prompt's own handshake.
const loopback = ['localhost', '127.0.0.1', '[::1]'].includes(globalThis.location?.hostname);
export const promptUnavailable = () => loopback && !!pageLayer && !pageLayer.ready;
export function preparePrompt(density) {
  if (pageLayer || exitTarget === 'menu') return;
  pageLayer = createLayer({ density });
  pageLayer.warm();
}

export function promptLayer(options) {
  if (exitTarget === 'menu') {
    return {
      show() { window.dispatchEvent(new Event('rax:menu')); },
      restore() { return false; },
      warm() {}, chart() {}, retune() {},
    };
  }
  pageLayer ??= createLayer(options);
  return pageLayer.attach(options);
}

function createLayer(game) {
  const density = () => game.density?.();
  // The frame can ask about the session before the world has loaded.
  const account = async (...args) => {
    if (location.origin !== 'https://rax.ac') return;
    const { promptAccount } = await import('./account.mjs');
    return promptAccount(...args);
  };
  const origin = loopback || location.hostname === 'aesthetic.computer'
    ? location.origin : 'https://aesthetic.computer';
  let frame, open = false, ready = false, piece = false, previous, chartBox = null, paperGrid, words = null;
  const send = () => {
    // A closed paper pauses its own loop. Let it paint once before pausing.
    if (!ready) return;
    frame.contentWindow?.postMessage({type:'rax:paper',open,chart:true,density:density(),...(open && words && {words})},origin);
    if (open) words = null;
  };
  const laidHere = g => !Number.isFinite(g.density) || Math.abs(g.density - density()) < 1e-3; // (an older prompt says no density: take its grid as before)
  const sendChart = () => {
    if (ready && open) frame.contentWindow?.postMessage({type:'rax:paper:chart',box:chartBox},origin);
  };
  const display = () => {
    // Chrome throttles animation frames in a hidden cross-site iframe.
    // Warm it transparent and inert, then hide it at its full size once ready.
    frame.style.opacity = !open ? '0' : piece ? '1' : '.76';
    frame.style.visibility = open || !ready ? 'visible' : 'hidden';
    frame.style.pointerEvents = open ? 'auto' : 'none';
    frame.inert = !open;
  };
  const update = () => {
    display();
    send();
    if (open) frame.contentWindow?.focus();
    game.cover?.(open && piece);
  };
  const warm = () => {
    if (frame) return;
    frame = document.createElement('iframe');
    frame.title = 'Prompt';
    frame.name = 'rax-prompt';
    frame.dataset.raxWindow = 'prompt-overlay';
    display();
    const at = density();
    // The moving world already fills the screen. Skip the second full-screen
    // composite and texture upload while the paper is over play.
    frame.src = origin + '/prompt:noglaze' + (at > 0 ? '?density=' + at : '');
    Object.assign(frame.style,{position:'fixed',inset:'0',width:'100%',height:'100%',border:'0',zIndex:'10000'});
    document.body.append(frame);
  };
  function close(room) {
    open = false;
    if (!piece) turnPaper(frame, false);
    if (game.independentDensity) game.grid(null);
    update();
    game.resume(room);
  }
  // The hidden Prompt pauses its frame loop. Retain its pixel size on
  // resize until it wakes up and reports the new measured paper edges.
  window.addEventListener('resize',()=>{
    if (!open && paperGrid && !game.independentDensity) game.grid?.({...paperGrid, width:undefined, height:undefined});
  });
  window.addEventListener('message',e=>{
    if (!frame || e.source!==frame.contentWindow || e.origin!==origin) return;
    // Older embedded prompts already ask their host to log in.
    if (e.data?.type === 'login' && open) return account('login');
    if (e.data?.type!=='rax:prompt') return;
    const {action,value}=e.data;
    if (action === 'session' && e.ports?.[0]) return account(action, e.ports[0], value);
    if (open && ['login','signup','logout'].includes(action)) return account(action);
    if (action==='density' && (value === null || value > 0)) { game.setDensity?.(value); send(); }
    if ((action==='ready' || action==='grid') && value?.pixel > 0 && value.width > 1 && value.height > 1 && laidHere(value)) {
      paperGrid = value;
      // A direct app window lays its own grid while the preloaded prompt sleeps: at the same density (the prompt follows this page's, above), so only the pixels' alignment is its own.
      if (open || !game.independentDensity) game.grid?.(value);
    }
    if (action==='toggle-chart' && open && !piece) game.toggleChart();
    if (action==='ready') {
      ready = true;
      display();
      send();
      if (open) { sendChart(); frame.contentWindow.focus(); }
      else if (loopback && game.enter && location.pathname === '/prompt') restore();
    }
    if (action==='piece') { piece=!!value; update(); }
    if (action==='show' && open) {
      if (history.state?.raxPrompt) history.replaceState(previous.state,'',previous.href);
      close(value);
    }
  });
  window.addEventListener('popstate',e=>{
    if (open && !e.state?.raxPrompt) close();
    else if (!open && e.state?.raxPrompt) show(false);
  });
  // `typed`: words the prompt opens with (Backspace in the world: client.mjs).
  function show(push=true, typed=null) {
    if (open) return;
    words = typed;
    warm();
    if (promptUnavailable()) {
      game.unavailable?.();
      return;
    }
    if (push) {
      previous={href:location.href,state:history.state};
      history.pushState({raxPrompt:true},'', '/prompt' + location.search); // (the address keeps its words, ?console=ff1 among them, for a reload: restore)
    }
    open = true;
    if (game.independentDensity && paperGrid) game.grid(paperGrid);
    game.enter();
    update();
    sendChart();
    if (!piece) turnPaper(frame, true);
  }
  // This page's density changed (a pad's View and d-pad, ⌘±): stand alone at it until the prompt has been laid at it too.
  function retune() {
    if (!frame) return;
    paperGrid = null;
    game.grid(null);
    send();
  }
  // 🔁 Loaded at /prompt (a reload with the prompt up, or Forward to it): the
  // game comes up with the prompt over it, as it was, and leaving the prompt
  // goes to the game's own address (2026-12-14, @jeffrey: "fix the
  // preexisting bugs": a reload there was rax.ac/prompt, a 404).
  function restore() {
    if (open || location.pathname !== '/prompt') return false;
    if (promptUnavailable()) { warm(); return false; }
    previous = {href: '/' + location.search, state: null};
    history.replaceState({raxPrompt:true}, '', location.href);
    show(false);
    return true;
  }
  function attach(options) {
    game = options;
    if (paperGrid && !game.independentDensity && laidHere(paperGrid)) game.grid(paperGrid);
    send();
    return {warm,show,retune,restore,chart(box) { chartBox = box; sendChart(); }};
  }
  return {warm,attach,get ready() { return ready; }};
}

// Warm paper follows the same lower-right crease in either hosting direction.
// Only animate the overlay. Its focus, history and input change immediately,
// and the live room keeps its camera and continues drawing underneath.
const turns = new WeakMap();
const turnMs = 280;
export function turnPaper(sheet, showing) {
  if (!sheet?.animate) return;
  const prior = turns.get(sheet);
  const start = prior?.currentTime ?? (showing ? 0 : turnMs);
  prior?.cancel();
  if (matchMedia('(prefers-reduced-motion: reduce)').matches) return;
  // The guest comes to the front as soon as play resumes. Keep the outgoing
  // paper above it just for the turn, without intercepting a click.
  const layer = showing ? {} : { zIndex: '1002', pointerEvents: 'none', visibility: 'visible' };
  const turn = sheet.animate([
    { ...layer, opacity: 0, clipPath: 'polygon(0 0, 0 0, 0 0, 0 0, 0 0)' },
    { ...layer, opacity: .62, clipPath: 'polygon(0 0, 100% 0, 100% 0, 0 100%, 0 100%)' },
    { ...layer, opacity: .76, clipPath: 'polygon(0 0, 100% 0, 100% 100%, 100% 100%, 0 100%)' },
  ], { duration: turnMs, easing: 'cubic-bezier(.4, 0, .25, 1)', fill: 'both' });
  turns.set(sheet, turn);
  turn.currentTime = start;
  turn.playbackRate = showing ? 1 : -1;
  turn.onfinish = () => {
    if (turns.get(sheet) === turn) turns.delete(sheet);
    turn.cancel();
  };
}
