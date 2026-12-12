import {sets} from "/oskie/scores/sets.mjs";
export function scorePiece(name, set) {
  let concert = false;
  function boot({hud, system, dom:{html}}) {
    const tour = system.merry;
    const pipeline = tour?.running ? tour.pipeline : [];
    const seconds = pipeline[0]?.duration;
    const names = pipeline.map(p => p.piece);
    const caption = name;
    const fixtures = sets[set];
    concert = (set !== "oskie-profile") && tour?.running && tour.loop && names.length === fixtures.length
      && fixtures.every(n=>names.includes(n)) && pipeline.every(p=>p.duration===seconds);
    const metadata=concert ? ' data-cuts-set="'+set+'" data-cuts-bpm="'+(tour.bpm||0)+'" data-cuts-order="'+names.join(',')+'" data-cuts-next="'+(tour.nextOrder||pipeline).map(p=>p.piece).join(',')+'" data-cuts-cycle="'+tour.cycleCount+'"' : '';
    const epoch=concert ? Date.now()-((tour.currentIndex*seconds*1000+tour.getUTCTime()-tour.currentPieceStart)/(tour.bpm ? tour.bpm/60 : 1)) : 0;
    const frame=concert ? '<span data-cuts-epoch="'+epoch+'" data-cuts-seconds="'+seconds+'"'+metadata+' hidden></span>' : '<iframe data-cut-epoch="'+epoch+'" title="'+name+'" src="/oskie/?score='+name+'&pixelScale=2&fps" allow="autoplay; gamepad"></iframe>';
    if (!pipeline.length) hud.label(caption);
    html`<style>
      #content {pointer-events:none}
      #content iframe {position:absolute;top:3px;left:0;width:100%;height:calc(100% - 3px);
        border:0;pointer-events:auto}
      [data-ac-hud-label] {position:absolute;z-index:1;pointer-events:auto}
      [data-ac-hud-label] canvas {width:100%;height:100%;image-rendering:pixelated}
    </style>${frame}<script>import("/oskie/scores/tour.mjs").then(m=>m.mount())</script><a data-ac-hud-label ${concert ? 'data-ac-hud-slot="oskie-cut-label"' : ''} href="/prompt" aria-label="${concert ? (tour.shuffle ? "mo" + String(seconds).replace(/^0/,"") + "*" : "mo" + String(seconds).replace(/^0/,"")) + (tour.bpm ? ":bpm"+tour.bpm : "") + " " + names.join(" ") : caption} — return to prompt" hidden></a>`;
  }
  function act({event, system}) {
    if (concert && event.is("signal")) {
      for (const message of event.signal) {
        if (message?.type === "oskie-tempo") system.merry?.setBpm?.(message.bpm);
        if (message?.type !== "oskie-cut") continue;
        if (system.merry?.running) system.merry.displayPiece = message.name;
      }
    }
  }
  function paint({wipe}) {wipe(18,24,35);return false;}
  return {boot,act,paint};
}
