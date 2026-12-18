// Keep the physical performance on room time. The band and house lights
// can follow the listener's pulse without ever moving a target.
import { flowerLines } from './flower-lines.mjs';

// Give the stone time to turn the camera and the flower time to grow.
export const HELLO = .55;
const colors = n=>[n>>16,n>>8&255,n&255].map(x=>x/255);
const cast = [null,
//   lamp     rim     bass  throat  gloss  answer   four-note call in semitones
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
].map((row,i)=>{
  if (!row) return null;
  const [lamp,rim,root,hz,gloss,answer,call]=row;
  return {lamp:colors(lamp),rim:colors(rim),root,hz,gloss,answer,call,beat:60/(110+i*2),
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

// Lead the audible attack a fraction, and let the jaw close a little late.
export function syllable(score,age) {
  const t=(age-HELLO)*40+.85;
  if (t<0 || t>=score.jaw.length) return 0;
  const n=Math.floor(t), k=t-n, a=score.jaw;
  const level=i=>(a[i-1]||0)*.24+(a[i]||0)*.52+(a[i+1]||0)*.24;
  return level(n)*(1-k)+level(n+1)*k;
}
