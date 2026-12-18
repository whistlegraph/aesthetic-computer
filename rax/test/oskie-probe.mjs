// A real seated player and the actual pixels delivered to Rax. Canvas
// ownership varies with the renderer and is private to the sandbox.
export const gardenPlayer = {
  guests:false, listHandles:async () => ['gardener'],
  verifyIdentity:async token => token === 'garden-test' && {handle:'gardener',sub:'test:gardener'},
};
export function probeGarden() {
  if (window !== top || location.protocol !== 'http:') return;
  window.acTOKEN = 'garden-test';
  window.gameFrames = window.gameSteps = window.gameTicks = 0;
  const ports = new WeakSet(), post = MessagePort.prototype.postMessage;
  MessagePort.prototype.postMessage = function(data,...rest) {
    if (data?.type === 'step' && data.shared === undefined) {
      window.gameInput = data.pad;
      window.gamePointer = data.pointer;
      window.gameKeys = data.keys;
      window.gameSteps++;
      window.gameTicks += data.steps;
      if (window.hangGame) { window.hangGame = false; return; }
      if (!ports.has(this)) {
        ports.add(this);
        // Keep the first 60 samples per port separate from any final
        // reply of the previous cartridge during a file change.
        const trace=window.gameStartFrames=[];
        this.addEventListener('message',({data}) => {
          if (data?.type !== 'pixels') return;
          window.gamePixels = data.pixels;
          window.gameFrames++;
          if (trace.length<60) trace.push([data.pixels[0],data.pixels[1],data.pixels[2],data.pixels[(180*256+128)*4+2]]);
          if (window.grass?.length < 60) grass.push(data.pixels[(180*256+128)*4+2]);
        });
      }
    }
    return post.call(this,data,...rest);
  };
}
