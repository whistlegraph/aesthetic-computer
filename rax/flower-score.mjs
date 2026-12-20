// Keep the physical performance on room time. The band and house lights
// can follow the listener's pulse without ever moving a target.
import { flowerLines, protestLines, protestCast } from './flower-lines.mjs';

// Give the stone time to turn the camera and the flower time to grow.
export const HELLO = .55;
const colors = n=>[n>>16,n>>8&255,n&255].map(x=>x/255);
const cast = [null,
//   lamp     rim     bass  throat  gloss  answer   four-note call in semitones, optional BPM
  [0xff4789,0x39ffda, 43,   312,     .69,    0,    [0,7,3,10]], // First Freak
  [0x65f7ac,0xff77ef, 41,   423,     .91,    0,    [0,3,7,12]], // Simple Screamer
  [0xff3c60,0xb29aff, 38,   156,     .53,    0,    [0,0,7,3]],  // Tongue Warrior
  [0xffbe34,0x36d5ff, 46,   180,     .97,    0,    [12,7,3,0]], // Dribbles
  [0x529cff,0xc0ff5b, 43,   466,     .48,    0,    [7,10,7,3]],
  [0x00f7ce,0xfe4c9f, 41,   337,     .85,    0,    [0,12,10,7]],
  [0xf951bb,0xffcb52, 38,   208,     .8,     7,    [0,7,0,10]], // Connected Tongues
  [0x8ee83b,0xf073ff, 36,   107,     .26,    0,    [0,3,5,3]],  // Fake Tree
  [0x6252ff,0x46faff, 43,   385,     .6,     0,    [12,10,5,3]],
  [0x05e0dd,0xff9e96, 46,   398,     .9,     0,    [7,3,10,0]],
  [0xff457c,0xa5ff43, 41,   232,     .57,    0,    [0,7,10,12]],
  [0xff6932,0xffdd70, 38,   265,     .76,    0,    [7,10,12,19]],
  [0x72fcdf,0xd383ff, 43,   344,     .91,   -5,    [0,2,3,7]],
  [0x68a2ff,0xffdb70, 41,   300,     .46,    7,    [3,7,5,10]],
  [0xfebb42,0x26f8e4, 38,   198,     .81,   12,    [0,10,3,12]],
  [0x8bf748,0xff5cb1, 43,   221,     .95,    0,    [0,3,7,14]], // Snack Back
  [0x4832fb,0xfbb532, 38,   216,    .69,    0,    [5,10,0,3], 142], // 17 · Rainbow Emptiness
  [0x32fb92,0x9f32fb, 36,   231,    .76,    0,    [0,2,3,7], 132], // 18 · Squashed & Destroyed
  [0x32fbaf,0xfb32e0, 38,   231,    .64,   -5,    [7,0,15,10], 122], // 19 · FREAK
  [0x99fb32,0x8e2cf5, 46,   270,    .73,    0,    [0,14,7,2], 130], // 20 · Eye Junk
  [0xa332fb,0x6bfb32, 41,   201,    .97,    0,    [0,12,7,5], 136], // 21 · Worried Sick
  [0x3c32fb,0x79fb32, 38,   271,    .92,    0,    [5,0,12,7], 138], // 22 · Scrappy & Awkward
  [0x32fb37,0xa532fb, 36,   246,    .77,    0,    [12,8,3,0], 118], // 23 · Spiral Displayer
  [0xfbad32,0x3235fb, 36,   198,    .79,    0,    [0,12,9,5], 126], // 24 · Right Turner
  [0xfbfb32,0xf632fb, 38,   364,    .93,    0,    [0,5,7,12], 132], // 25 · Rainbow Gothic
  [0xfb3264,0x32eafb, 40,   250,    .87,    0,    [0,15,10,7], 134], // 26 · Vicious Scaler
  [0x32a3fb,0xfb32f6, 40,   209,    .69,    0,    [3,8,12,0], 124], // 27 · Flat-stemmed & Happy
  [0x6932fb,0xf4fb32, 45,   272,    .89,    7,    [10,0,3,5], 122], // 28 · Purple & Daze
  [0xdb32fb,0x32fafb, 41,   206,    .67,    0,    [10,0,3,7], 140], // 29 · Broken Waypoint
  [0xfbc632,0x32fafb, 46,   200,    .94,    0,    [0,7,10,15], 118], // 30 · Muzzled Lion
  [0x89fb32,0x3282fb, 45,   224,    .6 ,    0,    [7,12,0,5], 128], // 31 · Outburst
  [0xfb32d8,0x74fb32, 43,   241,    .86,    0,    [15,0,7,10], 134], // 32 · Nonagonner
  [0xfbfb32,0x32fbfb, 45,   225,    .66,    0,    [0,10,7,3], 142], // 33 · Basically Bare
  [0xb132fb,0x32fbe2, 36,   348,    .84,    0,    [12,8,5,0], 128], // 34 · River of Tongue-dement
  [0xfb6e32,0x3237fb, 38,   342,    .67,    7,    [0,7,3,2], 140], // 35 · Quintet
  [0xfb32fb,0xfbe932, 36,   256,    .64,    0,    [0,12,8,3], 130], // 36 · Full Zebra
  [0x328dfb,0xfbe432, 41,   412,    .84,    0,    [5,3,0,10], 124], // 37 · Satisfied
  [0x32b4fb,0xfbab32, 38,   324,    .9 ,    0,    [7,14,0,2], 130], // 38 · Dashed Utterer
  [0x3269fb,0xd5fb32, 38,   200,    .59,    0,    [7,11,0,4], 138], // 39 · Happy Projection
  [0xfbe532,0x5232fb, 36,   270,    .69,    0,    [5,7,12,0], 124], // 40 · Pasty Crisis
  [0x32d2fb,0xfb32b1, 36,   406,    .92,    0,    [14,0,2,7], 126], // 41 · CMYK Broken
  [0xfbfa32,0x3271fb, 43,   241,    .79,    0,    [0,12,8,3], 118], // 42 · Square Squirm
  [0xfb32fb,0x2cf52c, 36,   205,    .66,    0,    [0,4,7,11], 124], // 43 · Pink Coil
  [0xd832fb,0x4ff52c, 40,   210,    .86,    0,    [9,12,0,5], 142], // 44 · Basic Rainbow Petal
  [0xfbf832,0x32fbce, 38,   387,    .56,    0,    [11,0,4,7], 124], // 45 · Melter
  [0x8ffb32,0xcd32fb, 38,   327,    .87,    0,    [0,2,7,14], 142], // 46 · Shacked Shrieker
  [0xf932fb,0x78fb32, 40,   376,    .79,    0,    [7,10,0,3], 138], // 47 · Hangers
  [0x32fb43,0xc032fb, 36,   192,    .8 ,    0,    [5,10,0,3], 128], // 48 · Backplane Poker
  [0x32fb8a,0xcf32fb, 45,   335,    .98,    0,    [5,3,0,10], 122], // 49 · Sad & Planar
  [0x32fb5c,0xfb3236, 40,   220,    .65,    0,    [0,10,7,3], 124], // 50 · Dead Projection
  [0x32fbfb,0xda32fb, 45,   363,    .93,    0,    [0,7,12,19], 118], // 51 · Chased
  [0xfb32fa,0xd0fb32, 36,   298,    .59,    0,    [10,15,0,7], 118], // 52 · First Base
  [0xf5fb32,0x325afb, 43,   307,    .78,    0,    [0,12,9,5], 128], // 53 · Borderline Pathetic
  [0x32fb47,0xfb4c32, 43,   193,    .67,    0,    [10,7,3,0], 142], // 54 · Crushed
  [0xfb4432,0x6532fb, 40,   253,    .89,    0,    [0,12,8,3], 132], // 55 · Chunky Nosebleeder
  [0xf932fb,0x32d8fb, 46,   260,    .84,    0,    [0,10,7,3], 132], // 56 · Nervously Flat
  [0x7532fb,0xa5fb32, 36,   225,    .68,    7,    [7,12,0,5], 118], // 57 · Gaping Quintet
  [0xe9fb32,0x4732fb, 38,   367,    .94,    0,    [5,7,12,0], 130], // 58 · Rocky No Face
  [0xfb327a,0x32fb9c, 46,   393,    .59,    0,    [15,10,7,0], 136], // 59 · Dismantled Outliner
  [0x32fbb7,0xfb32be, 40,   195,    .94,    0,    [10,5,3,0], 138], // 60 · Base Flower Eater
  [0x81fb32,0x3832fb, 40,   187,    .97,    0,    [7,3,0,10], 126], // 61 · Knotted
  [0xfba932,0xbe32fb, 46,   271,    .92,    0,    [8,3,0,12], 142], // 62 · Capital Freak
  [0xf532fb,0x32fbc1, 40,   344,    .65,    0,    [8,3,0,12], 132], // 63 · Senseless
  [0x326efb,0x45fb32, 38,   247,    .59,    0,    [12,7,5,0], 122], // 64 · Halftime
  [0xfbdf32,0x2c48f5, 36,   229,    .67,    0,    [0,7,3,2], 124], // 65 · Tubular CMYK
  [0xfb32db,0x2cf54c, 43,   376,    .96,    0,    [4,7,11,0], 132], // 66 · Monoprinted
  [0x326efb,0xcdfb32, 43,   238,    .63,    0,    [7,10,0,3], 138], // 67 · Parasitic Choker
  [0xfb32e1,0x44fb32, 41,   380,    .52,    0,    [11,0,4,7], 128], // 68 · Left Turner
  [0x32fb72,0xfb3269, 38,   224,    .91,    0,    [5,12,0,3], 140], // 69 · Focused Drooler
  [0xcefb32,0x325cfb, 43,   312,    .91,    0,    [2,7,14,0], 122], // 70 · Ultra Basic UWU
  [0xfb32e4,0x32dcfb, 38,   213,    .97,    0,    [2,7,14,0], 142], // 71 · Kooning
  [0x32fbf9,0xfb32fa, 36,   395,    .83,    0,    [0,2,7,14], 122], // 72 · Just Woke
  [0xfb32d0,0x32bafb, 41,   203,    .74,    0,    [4,0,11,7], 130], // 73 · Being There
  [0x329ffb,0xa2fb32, 36,   340,    .96,    0,    [12,7,0,19], 130], // 74 · Windmill
  [0xda32fb,0x4df52c, 36,   379,    .82,    0,    [10,7,0,15], 136], // 75 · Crossed Wireframe
  [0x97fb32,0x912cf5, 40,   248,    .89,    0,    [7,10,15,0], 122], // 76 · Monumental Wireframe
  [0xfb3232,0x32fbed, 41,   343,    .58,    0,    [7,12,0,5], 124], // 77 · Staying Put
  [0x32fbc6,0xfb9d32, 36,   267,    .89,    0,    [3,8,12,0], 128], // 78 · Clipping
  [0xfbf832,0xfb32f9, 43,   256,    .75,    0,    [2,0,7,3], 126], // 79 · Stood Up
  [0x32eefb,0xfb32f0, 46,   200,    .66,    0,    [2,0,14,7], 122], // 80 · Low Poly
  [0x61fb32,0xa132fb, 43,   380,    .64,    0,    [19,12,7,0], 128], // 81 · Barrel
  [0xfb32a7,0x32fbf9, 38,   358,    .56,    0,    [10,7,0,15], 142], // 82 · Weeper
  [0xfbef32,0xfb32c3, 36,   360,    .64,    0,    [7,12,19,0], 130], // 83 · Pink Ricochet
  [0x32fbf6,0xfbda32, 41,   338,    .94,    0,    [12,3,0,7], 132], // 84 · Idiosyncratic Sign Holder
  [0x3285fb,0xfb323a, 46,   410,    .87,    0,    [7,10,15,0], 142], // 85 · Homemaker
  [0x9efb32,0x329cfb, 36,   240,    .58,    0,    [5,0,12,7], 142], // 86 · Trick No Face
  [0x3299fb,0xfb3c32, 45,   246,    .6 ,    0,    [14,0,2,7], 138], // 87 · Rainbow Lion
  [0x32fb40,0x4432fb, 38,   230,    .57,    0,    [3,8,12,0], 142], // 88 · Pastel Baby
  [0xa0fb32,0x7d32fb, 36,   343,    .55,    0,    [10,0,3,5], 132], // 89 · Anthropromouthbleeder
  [0x3284fb,0xfbb632, 36,   220,    .74,    0,    [0,12,10,5], 118], // 90 · Somberstem
  [0x39fb32,0xfb32f4, 46,   225,    .85,    0,    [15,0,7,10], 128], // 91 · Junky Baby
  [0x4432fb,0xfb3232, 46,   300,    .86,    0,    [5,3,0,10], 128], // 92 · RGB Error
  [0x32fbf6,0xba32fb, 43,   239,    .95,    0,    [10,7,2,0], 118], // 93 · Hopeful Coiler
  [0x86fb32,0x3291fb, 41,   266,    .93,   12,    [5,3,0,12], 138], // 94 · UWU BFFs
  [0xe5fb32,0x3277fb, 45,   260,    .53,    0,    [2,0,14,7], 118], // 95 · Chill AF & Based
  [0x32adfb,0xfbfb32, 41,   246,    .87,    0,    [2,7,14,0], 132], // 96 · Ocular Charmer
  [0xd5fb32,0xfb32ea, 43,   373,    .93,    0,    [9,5,0,12], 140], // 97 · Heavy Soaker
  [0xe832fb,0x3dfb32, 40,   339,    .55,    0,    [3,0,10,7], 130], // 98 · Extroverted Bricolage
  [0xfb32fb,0x32a4fb, 43,   220,    .58,    0,    [0,7,10,15], 140], // 99 · Little Big UWU Ultra
  [0xfb3232,0x3232fb, 46,   345,    .69,    0,    [7,0,19,12], 128], // 100 · RGB Buzz
  [0xfb3632,0x3932fb, 38,   398,    .66,    0,    [0,15,10,7], 130], // 101 · Responsive & Adaptable
  [0xfbea32,0x8f32fb, 38,   245,    .78,    0,    [5,0,12,8], 122], // 102 · Pastel Monet Goddess
  [0xfb8832,0x323efb, 40,   240,    .89,    0,    [0,12,9,5], 142], // 103 · Framed Right Turner
  [0x4cfb32,0xfb3732, 38,   232,    .81,    0,    [0,19,12,7], 130], // 104 · Gee's Stem Bend
  [0x32fb5f,0xfb7432, 38,   346,    .74,    0,    [7,3,0,10], 130], // 105 · Base Mouthbleeder
  [0x96fb32,0x4132fb, 36,   321,    .61,    0,    [3,2,0,7], 120], // 106 · Clue Finder
  [0xfb32da,0x32fb9b, 36,   208,    .54,    0,    [7,3,0,10], 130], // 107 · Impressively Sad
  [0xbdfb32,0x6a2cf5, 36,   230,    .63,    0,    [2,0,14,7], 128], // 108 · Broken Off
  [0xfb6e32,0x32fb60, 43,   294,    .83,    0,    [12,7,0,19], 134], // 109 · Cut Off
  [0xfbc132,0x2c66f5, 43,   334,    .84,    0,    [7,12,19,0], 136], // 110 · Sinister Shape
  [0xfb3a32,0x32fb65, 36,   375,    .52,    0,    [5,0,14,7], 122], // 111 · Rainbow Wing
  [0x32fb83,0xfb4932, 45,   367,    .96,    0,    [10,7,3,0], 128], // 112 · Y Combinator Thing
  [0xfb32bf,0x32bdfb, 46,   332,    .76,    0,    [5,0,12,7], 124], // 113 · Ethereal Doodle
  [0xfb8d32,0x3632fb, 46,   375,    .67,    7,    [5,0,12,9], 130], // 114 · Trio
  [0x32cefb,0xfb3d32, 46,   278,    .85,    0,    [0,7,12,15], 132], // 115 · Personal Eye
  [0x3249fb,0x32fb43, 38,   263,    .59,    0,    [7,4,0,11], 138], // 116 · Chunky Grasslicker
  [0xfba232,0x32fb82, 41,   267,    .54,   -5,    [5,3,5,10], 122], // 117 · Three Dead Stems
  [0xfb3278,0x32f4fb, 43,   339,    .77,    0,    [0,12,7,5], 122], // 118 · Dead Stem
  [0x32fb63,0xfb4832, 36,   262,    .93,    0,    [5,7,9,0], 128], // 119 · Basically Dead
  [0xfafb32,0x3296fb, 43,   391,    .65,    0,    [3,5,10,0], 136], // 120 · Lovely Error
  [0x328afb,0xfb3232, 40,   316,    .66,    0,    [0,14,7,2], 132], // 121 · Dead Attacker
  [0xd7fb32,0x327efb, 36,   276,    .86,    0,    [0,19,12,7], 128], // 122 · Basically Lost
  [0xf232fb,0x32fbf5, 36,   224,    .88,    0,    [0,5,9,12], 118], // 123 · Dead & Lost
  [0x32fbf6,0xfb9932, 38,   219,    .77,    0,    [7,0,16,12], 132], // 124 · Love Note
  [0x3244fb,0xfb4432, 36,   274,    .68,    0,    [7,4,0,11], 120], // 125 · Blue on Blue
  [0xfb3a32,0x32fba4, 38,   364,    .69,    0,    [5,9,12,0], 138], // 126 · Out of Bounds Error
  [0xfbb932,0x3232fb, 38,   226,    .69,    0,    [19,0,7,12], 136], // 127 · Base Master UWU
  [0x32a2fb,0xf5852c, 43,   232,    .77,    0,    [7,10,15,0], 142], // 128 · Squiggle Destroyer Ultimate
].map((row,i)=>{
  if (!row) return null;
  const [lamp,rim,root,hz,gloss,answer,call,bpm=110+i*2]=row;
  const protests=protestCast[i].map(([slot,pitch],line)=>{
    // Fit the four pitches into the recorded phrase. Use the same
    // playback clock to animate the mouth on clients without sound.
    const jaw=Array.from(protestLines[slot][1],c=>parseInt(c,16)/15);
    const rates=call.map(n=>2**(Math.min(n,12)/18));
    if (line) rates.reverse();
    const mean=rates.reduce((a,b)=>a+b)/rates.length;
    const speed=2**((pitch-56)/110), step=(jaw.findLastIndex(v=>v>0)+1)/160/speed;
    return {slot,jaw,step,speed,rates:rates.map(r=>r*speed/mean)};
  });
  return {lamp:colors(lamp),rim:colors(rim),root,hz,gloss,answer,call,beat:60/bpm,protests,
    words:flowerLines[i][0],jaw:Array.from(flowerLines[i][1],c=>parseInt(c,16)/15)};
});
export const flowerScore = number=>cast[number];
export const flowerPulse = beat=>(.5+.5*Math.cos(beat*Math.PI*2))**2;

// The armed player rests near 72 BPM. Their existing rig already smooths
// changes of exertion, firing and health. Spectators get the base tempo.
export function flowerTempo(score,heart) {
  const push=Number.isFinite(heart) && heart>0 ? Math.max(-12,Math.min(80,heart-72)) : 0;
  return 60/score.beat+.425*push;
}
export const howlLength = score=>score.beat*1.85;

export function protestJaw(line,age) {
  if (age<0 || age>=4*line.step) return 0;
  let position=0;
  for (const rate of line.rates) {
    position+=rate*Math.min(line.step,age);
    age-=line.step;
    if (age<=0) break;
  }
  return syllable(line,HELLO+position);
}

// Lead the audible attack a fraction, and let the jaw close a little late.
export function syllable(score,age) {
  const t=(age-HELLO)*40+.85;
  if (t<0 || t>=score.jaw.length) return 0;
  const n=Math.floor(t), k=t-n, a=score.jaw;
  const level=i=>(a[i-1]||0)*.24+(a[i]||0)*.52+(a[i+1]||0)*.24;
  return level(n)*(1-k)+level(n+1)*k;
}
