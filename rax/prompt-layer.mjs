// On a direct visit the game owns the page. Give the real AC prompt the
// foreground without replacing the canvas, audio context or room socket.
// 🔬 One density for the game and the prompt over it (2026-12-14, @jeffrey:
// "make sure our prompt and rax dpy / density never goes out of sync with one
// another!"). This page keeps it (`density`, in rax.ac's own storage: the
// prompt's page is another site's and keeps nothing here). The prompt loads
// at it, hears it with every word sent down, and says a change of its own
// back up (`setDensity`); a grid laid at another density is a stale one.
export function promptLayer({resume,cover,enter,grid,toggleChart,independentDensity = false,density = () => undefined,setDensity = () => {}}) {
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
    frame.src = origin + '/prompt' + (at > 0 ? '?density=' + at : '');
    Object.assign(frame.style,{position:'fixed',inset:'0',width:'100%',height:'100%',border:'0',zIndex:'10000'});
    document.body.append(frame);
  };
  function close(room) {
    open = false;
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
      // A direct app window owns its zoom while the preloaded prompt sleeps.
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
      history.pushState({raxPrompt:true},'', '/prompt');
    }
    open = true;
    if (independentDensity && paperGrid) grid(paperGrid);
    enter();
    update();
  }
  // This page's density changed (a pad's View and d-pad, ⌘±): stand alone at it until the prompt has been laid at it too.
  function retune() {
    if (!frame) return;
    paperGrid = null;
    grid(null);
    send();
  }
  return {warm,show,retune,chart(box) { chartBox = box; sendChart(); }};
}
