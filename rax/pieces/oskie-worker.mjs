// Run the AC 2D player with the same opaque origin and worker isolation as
// its standalone host. The panel supplies the frame timer and audio output.
import { gameWorker } from '../oskie/runtime.mjs';

function panelWorker(start) {
  let next, ctx;
  start(callback => { next = callback; });
  const receive = self.onmessage;
  self.onmessage = async ({data}) => {
    if (data.type === 'start') {
      data.canvas = new OffscreenCanvas(data.width,data.height);
      ctx = data.canvas.getContext('2d');
      await receive({data});
    } else if (data.type === 'step' && next) {
      await receive({data:{...data,type:'input',pads:data.pad ? [data.pad] : []}});
      next();
      const pixels = ctx.getImageData(0,0,ctx.canvas.width,ctx.canvas.height).data;
      postMessage({type:'pixels',pixels},[pixels.buffer]);
    }
  };
}

function bridge(source) {
  addEventListener('message', event => {
    if (event.source !== parent || !event.ports[0] || event.data?.type !== 'start') return;
    const port = event.ports[0], cues = [];
    const worker = new Worker(URL.createObjectURL(new Blob([source],{type:'text/javascript'})));
    worker.onerror = () => port.postMessage({type:'error',error:'Game worker could not start'});
    worker.onmessage = ({data}) => {
      if (data?.type==='tone' && cues.length<32) cues.push(['tone',data.hz,data.seconds]);
      if (data?.type==='pixels') port.postMessage({...data,sounds:cues.splice(0)},[data.pixels.buffer]);
      if (data?.type==='ready' || data?.type==='error') port.postMessage(data);
    };
    port.onmessage = ({data}) => worker.postMessage(data);
    worker.postMessage({type:'start',bundle:event.data.bundle,...event.data.panel});
    addEventListener('pagehide',()=>worker.terminate(),{once:true});
  },{once:true});
}

export function workerDocument(nonce) {
  // Only the player's own scheduler uses this timer. Bundled game modules
  // load separately inside the worker and cannot close over it.
  const worker = '('+panelWorker+')(setTimeout => ('+gameWorker+')())';
  const script = ('('+bridge+')('+JSON.stringify(worker)+')').replaceAll('</','<\\/');
  return `<!doctype html><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'nonce-${nonce}' blob:; worker-src blob:; img-src blob: data:; media-src blob:; connect-src 'none'; base-uri 'none'; form-action 'none'"><body><script nonce="${nonce}">${script}</script></body>`;
}
