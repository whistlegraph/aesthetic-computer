// Inject only in a local test copy. A 50 ms chirp and a white square start
// in the same animation callback. The square lasts several capture periods.
export function installProbe() {
  if (window.top !== window || window.probingRax) return;
  if (!window.avTap) return void setTimeout(installProbe,100);
  window.probingRax = true;
  const {audio} = window.avTap;
  const signal = audio.createBuffer(1,2400,48000);
  const values = signal.getChannelData(0);
  for (let i=0;i<values.length;i++) {
    const t = i/48000;
    values[i] = .19 * Math.sin(Math.PI*i/2400)**2 * Math.sin(2*Math.PI*(2700*t+50000*t*t));
  }
  const overlay = document.createElement("canvas");
  overlay.width = 250; overlay.height = 76;
  overlay.style.cssText = "position:fixed;inset:0 auto auto 0;width:250px;height:76px;pointer-events:none;z-index:2147483647";
  document.documentElement.append(overlay);
  const ctx = overlay.getContext("2d",{alpha:false});
  let next = performance.now() + 2600, until = 0;
  function draw() {
    const at = Date.now(), now = performance.now();
    if (now >= next) {
      const src = audio.createBufferSource();
      src.buffer = signal;
      src.connect(window.avTap.tap);
      src.onended = () => src.disconnect();
      src.start(audio.currentTime);
      console.log("rax-av-marker",at);
      until = now + 130;
      next += 1169;
    }
    ctx.fillStyle = "#000";
    ctx.fillRect(0,0,250,76);
    ctx.fillStyle = "#fff";
    ctx.fillRect(68,16,8,32);
    if (now < until) ctx.fillRect(8,8,56,56);
    for (let i=0;i<20;i++) if ((at>>i)&1) ctx.fillRect(80+i*8,16,8,32);
    requestAnimationFrame(draw);
  }
  requestAnimationFrame(draw);
}
