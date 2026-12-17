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

export function promptLayer({resume,cover,enter,grid,toggleChart,independentDensity = false,density = () => undefined,setDensity = () => {}}) {
  if (exitTarget === 'menu') {
    return {
      show() { window.dispatchEvent(new Event('rax:menu')); },
      restore() { return false; },
      warm() {}, chart() {}, retune() {},
    };
  }
  const origin = /^(localhost|127\.0\.0\.1|aesthetic\.computer)$/.test(location.hostname)
    ? location.origin : 'https://aesthetic.computer';
  let frame, open = false, piece = false, previous, chartBox = null, paperGrid;
  const send = () => frame?.contentWindow?.postMessage({type:'rax:paper',open,chart:true,density:density()},origin);
  const laidHere = g => !Number.isFinite(g.density) || Math.abs(g.density - density()) < 1e-3; // (an older prompt says no density: take its grid as before)
  const sendChart = () => frame?.contentWindow?.postMessage({type:'rax:paper:chart',box:chartBox},origin);
  const update = () => {
    frame.style.opacity = piece ? '1' : '.76';
    // Keep the paused Prompt sized to the viewport. display:none gives
    // it a 1 × 1 grid, moving the HUD when the paper goes away.
    frame.style.visibility = open ? 'visible' : 'hidden';
    frame.inert = !open;
    send();
    if (open) frame.contentWindow?.focus();
    cover(open && piece);
  };
  const warm = () => {
    if (frame) return;
    frame = document.createElement('iframe');
    frame.title = 'Prompt';
    frame.name = 'rax-prompt';
    frame.dataset.raxWindow = 'prompt-overlay';
    frame.style.visibility = 'hidden';
    frame.inert = true;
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
    if (independentDensity) grid(null);
    update();
    resume(room);
  }
  // The hidden Prompt pauses its frame loop. Retain its pixel size on
  // resize until it wakes up and reports the new measured paper edges.
  window.addEventListener('resize',()=>{
    if (!open && paperGrid && !independentDensity) grid({...paperGrid, width:undefined, height:undefined});
  });
  window.addEventListener('message',e=>{
    if (!frame || e.source!==frame.contentWindow || e.origin!==origin || e.data?.type!=='rax:prompt') return;
    const {action,value}=e.data;
    if (action==='density' && (value === null || value > 0)) { setDensity(value); send(); }
    if ((action==='ready' || action==='grid') && value?.pixel > 0 && value.width > 1 && value.height > 1 && laidHere(value)) {
      paperGrid = value;
      // A direct app window lays its own grid while the preloaded prompt sleeps: at the same density (the prompt follows this page's, above), so only the pixels' alignment is its own.
      if (open || !independentDensity) grid(value);
    }
    if (action==='toggle-chart' && open && !piece) toggleChart();
    if (action==='ready') { send(); if (open) { sendChart(); frame.contentWindow.focus(); } }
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
  function show(push=true) {
    if (open) return;
    warm();
    if (push) {
      previous={href:location.href,state:history.state};
      history.pushState({raxPrompt:true},'', '/prompt' + location.search); // (the address keeps its words, ?console=ff1 among them, for a reload: restore)
    }
    open = true;
    if (independentDensity && paperGrid) grid(paperGrid);
    enter();
    update();
    if (!piece) turnPaper(frame, true);
  }
  // This page's density changed (a pad's View and d-pad, ⌘±): stand alone at it until the prompt has been laid at it too.
  function retune() {
    if (!frame) return;
    paperGrid = null;
    grid(null);
    send();
  }
  // 🔁 Loaded at /prompt (a reload with the prompt up, or Forward to it): the
  // game comes up with the prompt over it, as it was, and leaving the prompt
  // goes to the game's own address (2026-12-14, @jeffrey: "fix the
  // preexisting bugs": a reload there was rax.ac/prompt, a 404).
  function restore() {
    if (open || location.pathname !== '/prompt') return false;
    previous = {href: '/' + location.search, state: null};
    history.replaceState({raxPrompt:true}, '', location.href);
    show(false);
    return true;
  }
  return {warm,show,retune,restore,chart(box) { chartBox = box; sendChart(); }};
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
