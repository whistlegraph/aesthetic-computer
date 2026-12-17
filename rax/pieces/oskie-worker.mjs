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

export function workerDocument(nonce, source = '('+gameWorker+')()') {
  const script = ('('+bridge+')('+JSON.stringify(source)+')').replaceAll('</','<\\/');
  return `<!doctype html><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'nonce-${nonce}' blob:; worker-src blob:; img-src blob: data:; media-src blob:; font-src blob:; connect-src 'none'; base-uri 'none'; form-action 'none'"><body><script nonce="${nonce}">${script}</script></body>`;
}
