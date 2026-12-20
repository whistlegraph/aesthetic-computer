// Rebuild with node rax/sounds/bake-flower-voices.mjs (eSpeak NG and FFmpeg).
// One second per flower. Two throats get separately pitched takes.
import { execFileSync } from 'node:child_process';
import { writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';

// Voice, pitch, speed, bend in semitones, line. Short, so the first
// incoming shot is always audible, even on the last and fastest flower.
const lines=[
  [['f3',66,181, 4,'Freak out!']],
  [['f4',76,181, 9,"Don't blink!"]],
  [['m3',53,178,-4,'Taste this!']],
  [['m4',36,174,-6,'Drip, drop!']],
  [['f5',82,191, 5,'Down here!']],
  [['f2',73,189, 6,'Star power!']],
  [['m2',39,215,4,'Me?'],['f4',65,214,-3,'Us!']],
  [['m7',24,183,-6,"I'm a tree."]],
  [['m1',65,124,-8,'Whoa!']],
  [['f4',45,177,7,'Peekaboo!']],
  [['m5',81,205,4,'Hear me out!']],
  [['f1',54,177,7,'More sun!']],
  [['m4',77,145,-7,'Too tall!']],
  [['f3',59,209,4,'Hi!'],['m3',42,218,-3,'Bye!']],
  [['m2',58,196,7,'Ah!'],['f2',46,184,-6,'Choo!']],
  [['m3',70,169,5,'Snack time!']],
  [["m5",49,210,-7,"Empty inside!"]], // 17 · Rainbow Emptiness
  [["m2",47,179,3,"Squish!"]], // 18 · Squashed & Destroyed
  [["m1",48,194,4,"Spell it!"]], // 19 · FREAK
  [["m5",77,204,-4,"Look closer!"]], // 20 · Eye Junk
  [["m5",41,198,-4,"Don't worry!"]], // 21 · Worried Sick
  [["m3",78,197,-3,"Holding on!"]], // 22 · Scrappy & Awkward
  [["m3",53,205,-6,"Spin around!"]], // 23 · Spiral Displayer
  [["m4",40,216,7,"Right this way!"]], // 24 · Right Turner
  [["f2",65,192,-5,"Party time!"]], // 25 · Rainbow Gothic
  [["m3",64,204,-7,"Climb higher!"]], // 26 · Vicious Scaler
  [["m6",38,194,-6,"All smiles!"]], // 27 · Flat-stemmed & Happy
  [["m2",69,200,-7,"Double daze!"]], // 28 · Purple & Daze
  [["m1",41,197,7,"Wrong turn!"]], // 29 · Broken Waypoint
  [["m6",46,194,3,"Let me out!"]], // 30 · Muzzled Lion
  [["m7",46,187,6,"One tooth!"]], // 31 · Outburst
  [["m5",57,217,-5,"Count to nine!"]], // 32 · Nonagonner
  [["m7",42,201,5,"Barely here!"]], // 33 · Basically Bare
  [["f2",48,217,-3,"Down the river!"]], // 34 · River of Tongue-dement
  [["f2",57,202,5,"Sing in five!"]], // 35 · Quintet
  [["m1",58,180,-7,"Stripes!"]], // 36 · Full Zebra
  [["f2",79,202,-3,"Just right!"]], // 37 · Satisfied
  [["f4",51,222,7,"Dot, dot, dash!"]], // 38 · Dashed Utterer
  [["m6",38,183,-4,"Imagine!"]], // 39 · Happy Projection
  [["m4",72,204,-7,"I can't see!"]], // 40 · Pasty Crisis
  [["f2",76,210,-5,"Cross my eyes!"]], // 41 · CMYK Broken
  [["m2",50,174,7,"Basic!"]], // 42 · Square Squirm
  [["m3",44,197,7,"Spring back!"]], // 43 · Pink Coil
  [["m7",39,200,-3,"Turn around!"]], // 44 · Basic Rainbow Petal
  [["f5",65,207,-6,"I'm melting!"]], // 45 · Melter
  [["f5",38,204,-7,"Come on in!"]], // 46 · Shacked Shrieker
  [["f2",78,205,-6,"Snack attack!"]], // 47 · Hangers
  [["m3",40,176,-7,"Poke!"]], // 48 · Backplane Poker
  [["f5",53,205,6,"Heavy heart!"]], // 49 · Sad & Planar
  [["m1",38,201,5,"Dead ahead!"]], // 50 · Dead Projection
  [["f5",67,173,4,"Run!"]], // 51 · Chased
  [["m4",79,169,-4,"Safe!"]], // 52 · First Base
  [["f3",41,167,7,"Oh no!"]], // 53 · Borderline Pathetic
  [["m2",42,201,7,"Dry my eyes!"]], // 54 · Crushed
  [["m3",68,187,5,"Bless me!"]], // 55 · Chunky Nosebleeder
  [["m4",59,202,-5,"Still here!"]], // 56 · Nervously Flat
  [["m7",57,214,5,"All together!"]], // 57 · Gaping Quintet
  [["f1",58,204,-3,"Stone cold!"]], // 58 · Rocky No Face
  [["f5",71,216,4,"Hold together!"]], // 59 · Dismantled Outliner
  [["m5",39,214,5,"One more bite!"]], // 60 · Base Flower Eater
  [["m7",39,218,-4,"Tied in knots!"]], // 61 · Knotted
  [["m3",63,193,3,"Capital F!"]], // 62 · Capital Freak
  [["f4",53,205,4,"Feel nothing!"]], // 63 · Senseless
  [["m1",68,216,-4,"Halfway there!"]], // 64 · Halftime
  [["m6",51,198,5,"Full color!"]], // 65 · Tubular CMYK
  [["f4",78,227,4,"Handle with care!"]], // 66 · Monoprinted
  [["m6",53,175,-7,"Let go!"]], // 67 · Parasitic Choker
  [["f1",76,190,5,"Over here!"]], // 68 · Left Turner
  [["m7",46,214,5,"Eyes forward!"]], // 69 · Focused Drooler
  [["f5",36,188,-5,"Ooh woo!"]], // 70 · Ultra Basic UWU
  [["m6",46,214,-7,"Let it swing!"]], // 71 · Kooning
  [["f2",74,227,6,"Five more minutes!"]], // 72 · Just Woke
  [["m5",36,182,-3,"I'm here!"]], // 73 · Being There
  [["f1",43,222,7,"Catch the wind!"]], // 74 · Windmill
  [["f2",73,217,3,"Crossed wires!"]], // 75 · Crossed Wireframe
  [["m7",54,201,7,"Look at me!"]], // 76 · Monumental Wireframe
  [["f4",44,204,-7,"I live here!"]], // 77 · Staying Put
  [["m5",71,202,-5,"Clip through!"]], // 78 · Clipping
  [["m5",61,216,4,"Still standing!"]], // 79 · Stood Up
  [["m2",39,179,-6,"Flap!"]], // 80 · Low Poly
  [["f5",64,190,-6,"Roll out!"]], // 81 · Barrel
  [["f5",58,185,4,"A river!"]], // 82 · Weeper
  [["f2",70,181,-5,"Bounce!"]], // 83 · Pink Ricochet
  [["f3",50,213,3,"Read my sign!"]], // 84 · Idiosyncratic Sign Holder
  [["f1",79,227,7,"Make yourself at home!"]], // 85 · Homemaker
  [["m4",50,220,-5,"Trick or treat!"]], // 86 · Trick No Face
  [["m6",62,171,5,"Roar!"]], // 87 · Rainbow Lion
  [["m1",50,207,4,"Fly my flag!"]], // 88 · Pastel Baby
  [["f3",45,174,-3,"My lip!"]], // 89 · Anthropromouthbleeder
  [["m4",52,186,-6,"Oh dear!"]], // 90 · Somberstem
  [["m5",44,183,-5,"A gift!"]], // 91 · Junky Baby
  [["m1",79,178,3,"Error!"]], // 92 · RGB Error
  [["m4",53,183,-6,"Look up!"]], // 93 · Hopeful Coiler
  [["m1",61,204,5,"Best friends!"]], // 94 · UWU BFFs
  [["m7",58,193,5,"Whatever."]], // 95 · Chill AF & Based
  [["m7",59,190,7,"Hey there!"]], // 96 · Ocular Charmer
  [["f1",72,202,5,"Pour it on!"]], // 97 · Heavy Soaker
  [["f4",57,227,-5,"Make some noise!"]], // 98 · Extroverted Bricolage
  [["m2",56,192,7,"Too cute!"]], // 99 · Little Big UWU Ultra
  [["f3",61,174,-6,"Buzz!"]], // 100 · RGB Buzz
  [["f5",77,191,7,"Any shape!"]], // 101 · Responsive & Adaptable
  [["m6",62,200,-4,"Just a dab!"]], // 102 · Pastel Monet Goddess
  [["m3",62,204,-7,"Turn right!"]], // 103 · Framed Right Turner
  [["m1",53,193,-7,"Loop back!"]], // 104 · Gee's Stem Bend
  [["f2",62,189,-7,"Red alert!"]], // 105 · Base Mouthbleeder
  [["f4",41,174,-4,"A clue!"]], // 106 · Clue Finder
  [["m2",43,218,-6,"One more tear!"]], // 107 · Impressively Sad
  [["m2",45,167,6,"Snap!"]], // 108 · Broken Off
  [["m3",79,204,4,"Cut it out!"]], // 109 · Cut Off
  [["f1",49,207,6,"Just kidding!"]], // 110 · Sinister Shape
  [["f3",72,200,-7,"Take flight!"]], // 111 · Rainbow Wing
  [["f2",60,187,3,"Say why!"]], // 112 · Y Combinator Thing
  [["f5",39,199,5,"Did you see?"]], // 113 · Ethereal Doodle
  [["f1",73,207,6,"Three of us!"]], // 114 · Trio
  [["m5",79,182,-6,"Eye spy!"]], // 115 · Personal Eye
  [["m4",72,224,-7,"Taste the grass!"]], // 116 · Chunky Grasslicker
  [["m1",76,214,7,"Three strikes!"]], // 117 · Three Dead Stems
  [["f3",56,196,5,"Dead again!"]], // 118 · Dead Stem
  [["m2",60,209,-6,"One last curl!"]], // 119 · Basically Dead
  [["f4",69,174,7,"Oops!"]], // 120 · Lovely Error
  [["f3",42,227,-5,"Watch the spray!"]], // 121 · Dead Attacker
  [["m4",71,190,-3,"Wrong way!"]], // 122 · Basically Lost
  [["m2",47,192,-6,"In transit!"]], // 123 · Dead & Lost
  [["m6",51,187,4,"Love you!"]], // 124 · Love Note
  [["m7",79,202,7,"Feeling blue?"]], // 125 · Blue on Blue
  [["f1",66,210,-7,"Out of bounds!"]], // 126 · Out of Bounds Error
  [["m1",49,182,3,"Woo hoo!"]], // 127 · Base Master UWU
  [["m4",46,227,7,"Squiggle destroyer!"]], // 128 · Squiggle Destroyer Ultimate
];
const rate=24000;
function take([voice,pitch,speed,bend,text]) {
  const wav=execFileSync('espeak-ng',['--stdout','-D','-z','-v','en-us+'+voice,'-p',pitch,'-s',speed,text].map(String));
  const raw=execFileSync('ffmpeg',['-loglevel','error','-i','pipe:0','-ar',String(rate),'-af','highpass=f=95','-f','f32le','pipe:1'],{input:wav});
  const x=new Float32Array(raw.buffer,raw.byteOffset,raw.byteLength/4);
  const loud=v=>Math.abs(v)>.006;
  const first=Math.max(0,x.findIndex(loud)-320), last=Math.min(x.length,x.findLastIndex(loud)+450);
  // Bend the sound through the middle of the vowel, leaving its ends intact.
  const at=u=>first+(last-first)*(u-bend*.007*Math.sin(Math.PI*u));
  const pitchAt=u=>{
    const a=at(u), j=Math.floor(a);
    return (x[j]||0)*(1+j-a)+(x[j+1]||0)*(a-j);
  };
  const len=Math.min(.8,(last-first)/rate);
  if (len<.09) throw Error('No voice for '+text);
  return {text,len,pitchAt};
}
function bank(lines,file) {
  const pcm=new Float32Array(rate*lines.length);
  const levels=[];
  for(const [i,voices] of lines.entries()) {
    const takes=voices.map(take), gap=.042;
    const len=takes.reduce((n,t)=>n+t.len,0), scale=Math.min(1,.79/len);
    let where=0;
    for(const {len,pitchAt} of takes) {
      const n=Math.round(len*scale*rate), a=Math.round(where*rate)+rate*i;
      const voice=new Float32Array(n);
      let power=0;
      for(let j=0;j<n;j++) {
        const u=j/n;
        // A quiet detuned double and just a little grain on the lower voices.
        voice[j]=(pitchAt(u)+.25*pitchAt(u+.0025*Math.sin(12*u)))*Math.min(1,j/60,(n-j)/170);
        power+=voice[j]**2;
      }
      const gain=.24/Math.sqrt(power/n);
      for(let j=0;j<n;j++) pcm[a+j]=.91*Math.tanh(voice[j]*gain);
      where+=n/rate+gap;
    }
    // Bake the jaw track from this very take. It still moves on a muted client.
    let mouth='';
    for(let j=0;j<40;j++){
      const off=i*rate+j*600;
      let energy=0;
      for(const v of pcm.subarray(off,off+600)) energy+=v*v;
      mouth+=Math.round(Math.min(1,Math.sqrt(energy/600)*3.3)*15).toString(16);
    }
    levels.push([takes.map(t=>t.text).join(' '),mouth]);
  }
  execFileSync('ffmpeg',['-loglevel','error','-f','f32le','-ac','1','-ar',String(rate),'-i','pipe:0','-c:a','libmp3lame','-b:a','64k','-map_metadata','-1','-bitexact','-y',fileURLToPath(new URL(file,import.meta.url))],{input:Buffer.from(pcm.buffer)});
  return levels;
}

// Record both protests in each eSpeak throat. The flower's own pitch and
// melody are applied in the room, so two dozen takes cover the cast.
const voices=[...new Set(lines.flat().map(t=>t[0]))].sort();
const protests=bank(voices.flatMap(voice=>[
  [[voice,71,143,6,'No!']],[[voice,66,158,-4,'Help me!']],
]),'flower-protests.mp3');
const cast=lines.map(group=>[0,1].map(i=>{
  const [voice,pitch]=group[i%group.length];
  return [voices.indexOf(voice)*2+i,pitch];
}));
const levels=bank(lines,'flower-voices.mp3');
writeFileSync(new URL('../flower-lines.mjs',import.meta.url),
  '// Generated by sounds/bake-flower-voices.mjs. Jaw level at 40 Hz.\nexport const flowerLines=[null,\n'+
  levels.map(l=>'  '+JSON.stringify(l)+',').join('\n')+'\n];\n'+
  'export const protestLines='+JSON.stringify(protests)+';\n'+
  'export const protestCast=[null,'+cast.map(row=>JSON.stringify(row)).join(',')+'];\n');
