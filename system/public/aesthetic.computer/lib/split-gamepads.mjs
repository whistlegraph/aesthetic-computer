// Both a solo deck and a split seat use the same center dead zone and gain.
export function performanceAxis(value) {
  const distance = Math.min(1, Math.max(0, (Math.abs(value || 0) - .12) / .88));
  return Math.sign(value || 0) * distance * (.45 + .55 * distance);
}

// Installed in the split document. Poll only while a connected pad can perform.
export function connectSplitGamepads(bridge, axis = performanceAxis) {
  const players = new Map(), previous = new Map();
  let raf = 0;
  function release() {
    for (const frame of previous.keys()) {
      frame.contentWindow?.acSplitStick?.(0,0);
      frame.parentElement?.removeAttribute("data-pad");
    }
    previous.clear();
  }
  function tick() {
    raf = 0;
    let pads;
    try { pads = [...navigator.getGamepads()].filter(Boolean); } catch { release(); return; }
    if (!pads.length || document.hidden) { release(); players.clear(); return; }
    const active = new Map();
    for (const pad of pads) {
      const state = players.get(pad.index) || {seat:pad.index % bridge.frames.length, horizontal:0, vertical:0};
      const rawUltimate = !pad.mapping && /8bitdo.*ultimate 2/i.test(pad.id || "");
      const pressed = i => !!pad.buttons[i]?.pressed;
      // Linux exposes the Ultimate 2's raw hat on ABS_HAT0X/Y and its
      // shoulder switches on BTN_TL/TR. Standard pads expose D-pad buttons.
      const hatX = rawUltimate ? Math.round(pad.axes[6] || 0) : Number(pressed(15))-Number(pressed(14));
      const hatY = rawUltimate ? Math.round(pad.axes[7] || 0) : Number(pressed(13))-Number(pressed(12));
      const shoulder = rawUltimate ? 6 : 4;
      const horizontal = Math.sign(hatX || Number(pressed(shoulder+1))-Number(pressed(shoulder)));
      const dx = horizontal !== state.horizontal ? horizontal : 0;
      const dy = hatY !== state.vertical ? hatY : 0;
      const columns = bridge.columns || 1;
      state.seat = (state.seat + (dx || dy*columns) + bridge.frames.length) % bridge.frames.length;
      state.horizontal = horizontal; state.vertical = hatY;
      players.set(pad.index,state);
      const frame = bridge.frames[state.seat];
      const controls = active.get(frame) || {x:0,y:0,pad:pad.index};
      const x=axis(pad.axes[0]), y=axis(pad.axes[1]);
      if (Math.abs(x)>Math.abs(controls.x)) controls.x=x;
      if (Math.abs(y)>Math.abs(controls.y)) controls.y=y;
      active.set(frame,controls);
    }
    for (const key of players.keys()) if (!pads.some(p=>p.index===key)) players.delete(key);
    for (const frame of previous.keys()) if (!active.has(frame)) {
      frame.contentWindow?.acSplitStick?.(0,0);
      frame.parentElement?.removeAttribute("data-pad");
      previous.delete(frame);
    }
    for (const [frame,control] of active) {
      const last=previous.get(frame), receiver=frame.contentWindow?.acSplitStick;
      if (!receiver) continue;
      if (!last || last.x!==control.x || last.y!==control.y || last.receiver!==receiver) receiver(control.x,control.y);
      if (!last || last.pad !== control.pad) frame.parentElement.dataset.pad = String(control.pad % 4);
      previous.set(frame,{...control,receiver});
    }
    raf=requestAnimationFrame(tick);
  }
  const start=()=>{if (!raf) raf=requestAnimationFrame(tick);};
  function stop() {cancelAnimationFrame(raf);raf=0;release();}
  const visibility=()=>document.hidden ? stop() : start();
  window.addEventListener("gamepadconnected",start);
  document.addEventListener("visibilitychange",visibility);
  const focus=()=>{if (!document.hasFocus()) stop();};
  window.addEventListener("blur",focus);
  window.addEventListener("focus",start);
  start();
  return () => {
    stop();
    window.removeEventListener("blur",focus);
    window.removeEventListener("focus",start);
    window.removeEventListener("gamepadconnected",start);
    document.removeEventListener("visibilitychange",visibility);
  };
}
