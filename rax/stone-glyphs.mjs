// Butterfly Cosplayer (whistlegraph.org/imab). One stone per mark, keeping
// bends inside their strokes. Syllable, ink start/end in ms, simplified trace
// checked against the score in obby.test.mjs.
export const butterfly = [
  ["I'm",0,927,[71,226,72,241,67,258,62,270,57,271,30,258,18,247,9,234,1,207,0,176,4,163,20,150,51,144]], // lower left wing
  ["a",959,1816,[51,144,46,144,31,131,9,98,9,73,15,62,33,52,56,52,83,64,102,86]], // upper left wing
  ["but",1917,2444,[102,86,105,41,99,0]], // head, left edge
  ["ter",2446,2661,[99,0,141,4]], // head, top
  ["fly",2698,3334,[141,4,143,88]], // head, right edge
  ["flap",3802,4660,[143,88,155,86,169,74,188,67,221,70,230,77,237,94,240,123,229,144,223,151,185,154]], // upper right wing
  ["ping",4791,5640,[185,154,208,173,219,194,224,217,224,240,219,252,196,266,176,271,159,270,144,257,137,245,133,220]], // lower right wing
  ["for",5755,5987,[133,220,126,267,125,307,117,340]], // foot, right edge
  ["you",5993,6441,[117,340,74,340]], // foot, bottom
  ["guys",6446,7232,[74,340,75,287,81,251,71,224]], // foot, left edge
  ["just",7672,8309,[143,88,105,86]], // head, bottom
  ["a",8633,9314,[71,224,97,227,133,220]], // foot, top
  ["cos",9581,10418,[102,86,93,121,90,162,80,214,75,224]], // body, left edge
  ["tume",10452,11267,[143,88,144,98,137,129,137,184,133,220]], // body, right edge
  ["I",11515,11953,[52,86,90,109,102,121]], // left wing detail
  ["put",11991,12465,[138,131,167,119,176,114,177,103]], // right wing detail
  ["on",12472,13399,[106,226,101,242,102,264,92,332]], // divide the feet
  ["in",13424,13899,[114,13,115,15]], // left eye
  ["my",13928,14449,[127,14,127,18]], // right eye
  ["room",14475,15236,[113,38,130,42]], // mouth
];

// Sad Campfire (whistlegraph.org/fire), Alex Freundlich's lower-register
// take 6942774602644868357. Syllable, source audio in ms, pen trace in
// the 260 × 270 crop at (210,560), sung MIDI note. The pen often leads
// the voice. Keep continuous lines joined when dividing them across pads.
export const campfire = [
  ["It's",50,568,[102,93,96,93,87,99,78,109,72,122],47],
  ['chil',580,1410,[72,122,68,140,70,151,76,165,86,172,96,174,105,172],51],
  ['ly',1410,2100,[105,172,115,166,122,157,123,150,120,143,115,140,109,140,105,144],54],
  ['but',2350,2640,[122,157,145,157],59],
  ['I',2640,2860,[145,157,163,158],59],
  ['keep',2930,3310,[163,158,184,158],59],
  ['burn',3580,4380,[192,148,187,150,184,156,184,164,188,171,195,174,207,173,216,168,223,158],51],
  ['ing',4380,5170,[223,158,229,144,230,135,226,124,218,114,204,106],54],
  // From the right shoulder, across the three tips of the fire.
  ['for',5500,5750,[204,106,206,70,205,52,201,33],59],
  ['peo',5770,6070,[201,33,191,44,171,61],59],
  ['ple',6070,6420,[171,61,153,33,142,23],59],
  ['who',6420,6920,[142,23,139,40,134,56],59],
  ["aren't",6990,7460,[134,56,113,32],58],
  ['a',7510,7990,[113,32,113,51,105,78,104,87,108,96,119,105],56],
  ['round',7990,8660,[119,105,128,110,138,111,148,108,154,103,154,97,150,94,145,95,143,100,144,107],54],
  ['an',8660,8890,[144,107,151,110,161,109,170,106,176,101],47],
  ['y',8890,9190,[176,101,177,95,174,92,170,93,167,98,168,105],47],
  ['more',9190,9810,[168,105,175,110,183,111,193,109,204,104],47],
  // Drooping eyelids.
  ['all',10410,11120,[175,84,176,92,180,98,186,100],49],
  ['a',11120,11410,[148,88,145,94],51],
  ['lone',11410,12480,[145,94,142,98,137,100],51],
  // Cut end of the log, branch, long edge, then the curl of grain.
  ['some',13265,13850,[73,157,25,160],47],
  ['bo',13820,14430,[25,160,26,184,17,217,15,232,18,240,24,243,37,241],51],
  ['dy',14430,14790,[25,160,35,178,40,203,44,225,42,236,37,241],54],
  ['stomp',14790,15570,[28,243,58,243,84,239],56],
  ['me',15840,16210,[87,226,80,259,82,261],54],
  ['out',16210,16600,[82,261,98,256,125,232],54],
  ['of',16740,17010,[111,244,166,240,221,239],51],
  ['my',17010,17380,[221,239,229,200,236,159],47],
  ['mi',17380,17940,[236,159,223,158],49],
  ['se',18310,18740,[27,219,24,223,26,227,31,227,33,223],51],
  ['ry',18740,19650,[33,223,30,209,29,196],51],
];

// Lately When I Fly (whistlegraph.org/l8ly), from the pen drawing in
// system/public/whistlegraph.org/glyphs/l8ly.jpg.
const flight = [
  [144,152,154,168,170,150],
  [140,208,116,205,101,199,99,192,103,184,115,177,136,171,178,168,197,170,208,180,207,189,198,198,180,204],
  [148,190,141,203,140,216,145,224,153,222,165,211,178,191],
  [126,186,126,189], [193,181,193,184],
  [126,207,126,237], [181,207,181,233],
  [124,210,115,226,113,241,118,257,109,274],
  [119,257,121,275], [119,257,131,268],
  [183,208,197,221,202,234,200,249,189,261],
  [200,249,195,269], [200,249,206,266],
  [83,257,111,244,140,239,172,235,190,229,204,219],
  [123,292,142,269,156,258,168,254,175,256,174,262,160,275,173,272,181,277,181,284,177,289,123,292],
  [60,207,84,197], [69,187,81,185],
];

function trace(lines,cx,cy,span) {
  return lines.map(path=>{
    const points=[];
    for (let i=0;i<path.length;i+=2) points.push([(path[i]-cx)/span,(cy-path[i+1])/span]);
    return points;
  });
}
export const IMAB = trace(butterfly.map(row=>row[3]),120,170,340);
export const L8LY = trace(flight,134,221,149);

const stages = IMAB.map((_,i)=>IMAB.slice(0,i+1));
export const padGlyph = i => stages[i] || [];

// @jeffrey's Notepat hook in pop/imab/melody.json.
const hook = [
  60,67,60,60,60, 60,72,60,60,60,
  67,65,64,62, 64,64,62,60,60,60,
];
// In the recording these long pairs finish a little sooner so a fast
// second landing won't bury the first.
const phraseMillis = {0:655,1:610,5:675,6:680,11:610,12:610,13:610};
export const attackDelay = .008;

function score(marks,paths,melody,bank) {
  // Leave the end of each second free for the separate harmony sample.
  const durations=marks.map(([,a,b])=>Math.min(930,Math.max(440,b-a)));
  const voice=durations.map((ms,i)=>marks===butterfly ? phraseMillis[i] ?? ms : Math.min(680,ms));
  // Even frame counts give an exact midpoint at up to 144 Hz.
  const frames=durations.map(ms=>2*Math.ceil(72*(attackDelay+ms/1000)));
  const distances=paths.map(path=>{
    const d=[0];
    for (let k=1;k<path.length;k++)
      d.push(d[k-1]+Math.hypot(path[k][0]-path[k-1][0],path[k][1]-path[k-1][1]));
    return d;
  });
  return {marks,paths,melody:Object.freeze(melody),bank,durations,voice,frames,distances};
}
const imab=score(butterfly,IMAB,hook,'imab-pop.mp3');
const fire=score(campfire,trace(campfire.map(row=>row[3]),125,142,244),campfire.map(row=>row[4]),'fire.mp3');
// Older checkpoints and replays have no song code.
export const obbyScore = song => song==='fire' ? fire : imab;
export const sungMillis = (i,song) => obbyScore(song).durations[i];
export const voiceMillis = (i,song) => obbyScore(song).voice[i];
export const strokeDuration = (n,song) => attackDelay+sungMillis(n-1,song)/1000;
export const strokeFrames = imab.frames;
export function strokeFrame(n, seconds=0, still=false, song) {
  const score=obbyScore(song);
  const t=Math.max(0,Math.min(1,seconds/strokeDuration(n,song)));
  const frames=score.frames[n-1];
  const phase=still ? Number(t>0) : Math.round(frames*t)/frames;
  return {i:n-1,phase,syllable:score.marks[n-1][0],...(song==='fire' && {song})};
}
export const butterflyFrame = strokeFrame;

// A fractional vertex index lets the stone and the pixel score reveal
// their original geometry, even where a bend would move a new end cap.
export function strokeCut({i,phase,song}) {
  const d = obbyScore(song).distances[i];
  if (phase>=1) return d.length-1;
  if (phase<=0) return 0;
  const at = d.at(-1)*(1-(1-phase)**2);
  const k = d.findIndex(v=>v>=at), f = (at-d[k-1])/(d[k]-d[k-1]);
  return k-1+f;
}
export function penStroke(frame,cut=strokeCut(frame)) {
  const path = obbyScore(frame.song).paths[frame.i];
  if (cut>=path.length-1) return path;
  if (cut<=0) return [path[0]];
  const k = Math.ceil(cut), f = cut-(k-1);
  const tip = path[k-1].map((v,j)=>v+(path[k][j]-v)*f);
  return [...path.slice(0,k),tip];
}

// Continuous ribbons, with a dark cut under the lighter inlay. Short spans
// also let the strokes follow the curvature of the rolling ball.
export function engrave(quad,project,paths,ink,shade,curved=false,weight=1,through=Infinity) {
  for (const [width,layer,color] of [[.033,0,shade],[.017,1,ink]]) {
    if (color==null) continue;
    for (const path of paths) {
      let prev;
      for (let i=0;i<path.length && i-1<through;i++) {
        const [x,y]=path[i], a=path[Math.max(0,i-1)], b=path[Math.min(path.length-1,i+1)];
        const dx=b[0]-a[0], dy=b[1]-a[1], scale=width*weight/(Math.hypot(dx,dy)||1);
        const cap=i===0 ? -1 : i===path.length-1 ? 1 : 0;
        const edge=[-1,1].map(side=>[x+scale*(cap*dx-side*dy),y+scale*(cap*dy+side*dx)]);
        if (prev) {
          const count=curved ? Math.ceil(Math.hypot(x-a[0],y-a[1])/.085) : 1;
          const cross = t=>edge.map(([u,v],j)=>project(prev[j][0]*(1-t)+u*t,prev[j][1]*(1-t)+v*t,layer));
          let pair=cross(0);
          const end=Math.min(1,through-(i-1)), segments=Math.ceil(end*count);
          for (let k=1;k<=segments;k++) {
            const next=cross(Math.min(k/count,end));
            quad(pair[0],pair[1],next[1],next[0],color);
            pair=next;
          }
        }
        prev=edge;
      }
    }
  }
}
