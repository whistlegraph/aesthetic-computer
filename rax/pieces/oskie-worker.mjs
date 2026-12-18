// Workers created here inherit the opaque frame's origin and CSP. Transfer
// the port once so neither input nor pictures take a detour through its DOM.
import { gameWorker } from '../oskie/runtime.mjs';

function bridge(source) {
  addEventListener('message', event => {
    if (event.source !== parent || !event.ports[0] || event.data?.type !== 'start') return;
    const port = event.ports[0];
    try {
      const url = URL.createObjectURL(new Blob([source],{type:'text/javascript'}));
      const worker = new Worker(url, {name:'Rax .oskie'});
      worker.postMessage(event.data, [port]);
      addEventListener('pagehide', () => worker.terminate(), {once:true});
    } catch (error) {
      port.postMessage({type:'error', error:error.message});
    }
  }, {once:true});
}

// On the Rax panel the cue travels on the existing game port ahead of the
// corresponding pixels. No audio bytes or general-purpose URL cross it.
function samplePort() {
  addEventListener('message',event=>{
    const port=event.ports[0];
    if (port) self.oskieSample=(name,offset,duration,volume)=>
      port.postMessage({type:'sample',name,offset,duration,volume});
  },{once:true});
}

export function workerDocument(nonce, source = '('+samplePort+')();('+gameWorker+')()') {
  const script = ('('+bridge+')('+JSON.stringify(source)+')').replaceAll('</','<\\/');
  return `<!doctype html><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'nonce-${nonce}' blob:; worker-src blob:; img-src blob: data:; media-src blob:; font-src blob:; connect-src 'none'; base-uri 'none'; form-action 'none'"><body><script nonce="${nonce}">${script}</script></body>`;
}

// Some older cartridges listen to DOM edges and poll the Gamepad API.
// Run this inside the opaque frame. It sees only the stone's own inputs.
function panelEvents(buttons) {
  addEventListener('message',event=>{
    if (event.source!==parent || event.data?.type!=='start' || !event.ports[0]) return;
    const {width,height}=event.data.panel;
    let focused=false, pads=[], keys=new Set(), last={};
    Object.defineProperties(window,{
      innerWidth:{value:1080*width/height},
      innerHeight:{value:1080},
    });
    Object.defineProperty(document,'hasFocus',{value:()=>focused});
    Object.defineProperty(navigator,'getGamepads',{value:()=>pads});
    const key=(type,code)=>dispatchEvent(new KeyboardEvent(type,{code,cancelable:true}));
    event.ports[0].addEventListener('message',({data})=>{
      if (data.type!=='step') return;
      const {pointer:p,pad}=data;
      const wasFocused=focused;
      focused=data.focused || p.down;
      const next=new Set(data.keys);
      for (const code of keys) if (!next.has(code)) key('keyup',code);
      for (const code of next) if (!keys.has(code)) key('keydown',code);
      keys=next;
      const point=type=>dispatchEvent(new PointerEvent(type,{clientX:p.x,clientY:p.y,
        pointerType:'mouse',button:0,buttons:p.down ? 1 : 0,cancelable:true}));
      // The initial dock cursor is stationary and may be over a menu row.
      if (p.active && (p.down || (wasFocused && last.active)) && (p.x!==last.x || p.y!==last.y)) point('pointermove');
      if (p.down && !last.down) point('pointerdown');
      if (!p.down && last.down) point('pointerup');
      last=p;
      pads=pad ? [{id:'Rax',index:0,connected:true,mapping:'standard',
        axes:[pad.leftX,-pad.leftY,pad.rightX,-pad.rightY],
        buttons:buttons.map(name=>{
          const pressed=!!name && pad.down.includes(name);
          return {value:Number(pressed),pressed,touched:pressed};
        })}] : [];
    });
  },{once:true});
}

export function eventDocument(nonce, source, buttons) {
  const script=('('+panelEvents+')('+JSON.stringify(buttons)+');'+source).replaceAll('</','<\\/');
  return `<!doctype html><meta charset="utf-8"><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'nonce-${nonce}' blob:; img-src blob: data:; media-src blob:; font-src blob:; style-src 'unsafe-inline'; connect-src blob:; base-uri 'none'; form-action 'none'"><body><script nonce="${nonce}">${script}</script></body>`;
}
