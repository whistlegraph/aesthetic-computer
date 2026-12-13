// Silver Room. Three bars at 90 BPM. One cell is an eighth note.
// Ada (soprano), June (second soprano), Ruth (mezzo), Bea (contralto).
const singers=[
  {figure:"ada",  formant:1.04, vibratoHz:5.8, vibratoDepth:.009, breath:.032, attack:.026},
  {figure:"june", formant:.98,  vibratoHz:5.1, vibratoDepth:.006, breath:.040, attack:.033},
  {figure:"ruth", formant:.92,  vibratoHz:4.9, vibratoDepth:.008, breath:.021, attack:.023},
  {figure:"bea",  formant:.88,  vibratoHz:4.6, vibratoDepth:.006, breath:.026, attack:.035},
];
const sections=[
  [
    [0,0,0,0,69,-1,72,-1, 74,-1,72,69,67,-1,69,-1, 72,-1,-1,-1,69,-1,0,0],
    [0,0,65,-1,-1,-1,64,-1, 65,-1,-1,-1,64,-1,65,-1, 67,-1,-1,-1,65,-1,0,0],
    [0,62,-1,-1,60,-1,-1,-1, 62,-1,-1,-1,60,-1,-1,-1, 64,-1,-1,-1,60,-1,0,0],
    [50,-1,-1,-1,53,-1,-1,-1, 50,-1,-1,-1,48,-1,-1,-1, 48,-1,52,-1,53,-1,-1,0],
  ],[
    [72,-1,74,76,77,-1,0,0, 0,0,0,0,74,-1,72,-1, 69,-1,67,69,72,-1,-1,0],
    [0,0,0,0,67,-1,69,71, 72,-1,-1,0,0,0,65,-1, 65,-1,64,65,67,-1,-1,0],
    [60,-1,-1,-1,0,0,0,0, 62,-1,64,65,67,-1,65,-1, 60,-1,-1,-1,64,-1,-1,0],
    [53,-1,-1,-1,52,-1,-1,-1, 50,-1,-1,-1,48,-1,50,52, 53,-1,-1,-1,48,-1,-1,0],
  ],[
    [77,-1,-1,76,74,-1,72,-1, 69,-1,72,-1,74,-1,76,-1, 77,-1,-1,-1,76,-1,-1,0],
    [69,-1,72,-1,71,-1,67,-1, 65,-1,67,-1,69,-1,72,-1, 72,-1,-1,-1,71,-1,-1,0],
    [65,-1,-1,-1,62,-1,64,-1, 60,-1,64,-1,65,-1,67,-1, 69,-1,-1,-1,67,-1,-1,0],
    [53,-1,-1,-1,55,-1,-1,-1, 53,-1,52,-1,50,-1,48,-1, 53,-1,-1,-1,52,-1,-1,0],
  ],[
    [74,-1,72,69,67,-1,69,-1, 72,-1,74,-1,76,-1,-1,0, 77,-1,-1,-1,-1,-1,-1,0],
    [65,-1,67,-1,64,-1,65,-1, 67,-1,69,-1,72,-1,-1,0, 72,-1,-1,-1,-1,-1,-1,0],
    [62,-1,60,-1,59,-1,60,-1, 64,-1,65,-1,67,-1,-1,0, 69,-1,-1,-1,-1,-1,-1,0],
    [50,-1,-1,-1,52,-1,53,-1, 48,-1,50,-1,52,-1,-1,0, 53,-1,-1,-1,-1,-1,-1,0],
  ],
];
export const quartetScore={};
for(const [shot,parts] of sections.entries()){
  for(const [i,phrase] of parts.entries()){
    const singer=singers[i];
    const name=singer.figure+["air","lace","rise","rest"][shot];
    quartetScore[name]={bars:3,stepRate:6,scenery:"recital",baked:true,shot,level:.46,part:"top",
      figure:singer.figure,voice:i+1,timbre:"singer",singer,
      notes:phrase.flatMap(n=>[n,n===0 ? 0 : -1])};
  }
}

// Each full-screen take uses its own high-refresh bake of an ensemble phrase.
export const quartetSolos=Object.fromEntries(
  ["adarise","junelace","ruthrest","beaair"].map(style=>{
    const part=quartetScore[style];
    return [part.figure,{...part,bakedFps:144}];
  })
);
