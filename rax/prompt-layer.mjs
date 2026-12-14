// On a direct visit the game owns the page. Give the real AC prompt the
// foreground without replacing the canvas, audio context or room socket.
export function promptLayer({resume,cover,enter,grid,toggleChart,independentDensity = false}) {
  const origin = /^(localhost|127\.0\.0\.1|aesthetic\.computer)$/.test(location.hostname)
    ? location.origin : 'https://aesthetic.computer';
  let frame, open = false, piece = false, previous, chartBox = null, paperGrid;
  const send = () => frame?.contentWindow?.postMessage({type:'rax:paper',open,chart:true},origin);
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
    frame.src = origin+'/prompt';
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
    if ((action==='ready' || action==='grid') && value?.pixel > 0 && value.width > 1 && value.height > 1) {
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
  return {warm,show,chart(box) { chartBox = box; sendChart(); }};
}
