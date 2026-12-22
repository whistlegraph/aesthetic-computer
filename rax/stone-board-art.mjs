// A curved slab of the bank's own granite. Each inset has a flat face for
// the lettering, a cut bevel and a separate seam that lights under the hand.
import { boardSurface, boardKeys, boardIds, boardEnabled, travelKey } from './stone-board.mjs';
import { model } from './paint.mjs';
import { screen } from './project.mjs';
import { SYMBOLS, SYMBOL_INKS } from './symbols.mjs';
import { stoneMesh, band } from './stone-plug.mjs';

const walker=['..###..###..','.gaaaaaaaag.','.gaggagaaag.','.gkkkggkkkg.','.gkykggkyyk.','.gkkkggkkkg.','.ggggkkgggg.','..gkkkkkkg..','..gkokkokg..','..gggggggg..'];
const sights=['.....oo.....','...##oo##...','..#..oo..#..','.#........#.','ooo..##..ooo','ooo..##..ooo','.#........#.','..#..oo..#..','...##oo##...','.....oo.....'];
const torch=['..y..y..y..','...yyyyy...','...ooooo...','...o###o...','....ooo....','....oyo....','....o#o....','....o#o....','....o#o....','....ooo....'];
const zombie={g:0x76e75d,a:0xc5ff85};
const marks={
  'foundry-zombies':['FOUNDRY',walker,0xb9ff61,0xffb044,zombie],
  'silt-zombies':['SILT',walker,0xb9ff61,0x65e0ff,zombie],
  blackout:['BLACKOUT',torch,0xd293ff,0xe4acff],
  foundry:['FOUNDRY',sights,0xff493c,0xffb044],
  silt:['SILT',sights,0xff493c,0x65e0ff],
  obby:['OBBY',SYMBOLS.butterfly,0xff84d8,0xffb4e6],
  campfire:['CAMPFIRE',SYMBOLS.campfire,0xff9135,0xffb765],
  jungle:['JUNGLE',SYMBOLS.palm,0x56fa93,0x70ffbe],
  drawing:['FUNGUS',SYMBOLS.fungushead,0xc06ffa,0xe0adff],
  flower:['FLOWERS',SYMBOLS.flower,0xffec6b,0xff9cce],
  soccer:['RAXBALL',SYMBOLS.soccer,0x74ffbf,0xbaffad],
  rocket:['ROCKET',SYMBOLS.rocket,0xf76c58,0xff9b6d],
  saber:['RAXETTE',SYMBOLS.sabers,0xff6dba,0x7fe5ff],
  'flying-heads':['HEADS',SYMBOLS.head,0xff4e59,0xff939a],
};

// Three columns leave eight full letters on a stone smaller than a metre.
const strokes={
  A:'25755',B:'65656',C:'34443',D:'65556',E:'74647',F:'74644',G:'34553',
  H:'55755',I:'72227',J:'11152',K:'55655',L:'44447',M:'57755',N:'57775',
  O:'25552',P:'65644',Q:'25573',R:'65655',S:'34216',T:'72222',U:'55557',
  V:'55552',W:'55775',X:'55255',Y:'55222',Z:'71247',
};

function plate(key,texture) {
  const {id,point:p}=key;
  const [title,icon,tint,ink,custom]=marks[id];
  const shape=[[-.32,.41],[.325,.41],[.41,.32],[.41,-.30],[.31,-.41],[-.31,-.41],[-.41,-.31],[-.41,.32]];
  const rim=(scale,d)=>shape.map(([x,y])=>p(x*scale,y*scale,d));
  const body=stoneMesh(texture,({quad,tri})=>{
    const socket=rim(1,-.079), lip=rim(.96,-.029), face=rim(.866,-.006);
    band(quad,socket,lip,0x202534);
    band(quad,lip,face,i=>[0xe0e2d3,0xbdbab4,0x7d8290,0x686777,0x494659,0x685e6a,0xa59e96,0xd4cdbe][i]);
    for (let j=0;j<face.length;j++) tri(p(0,0,-.006),face[j],face[(j+1)%face.length],0x343546);
  });
  const carving=screen(model(({quad})=>{
    function rect(x,y,w,h,color,d=.005) {
      quad(p(x,y,d),p(x+w,y,d),p(x+w,y-h,d),p(x,y-h,d),color);
    }
    const paint={...SYMBOL_INKS,'#':tint,...custom};
    const size=Math.min(.52/icon[0].length,.422/icon.length);
    // Fuse adjacent pixels of one colour. These are static meshes, shared
    // by the main view, the water and the silvered bank.
    icon.forEach((row,i)=>{
      for(let j=0,k;j<row.length;j=k) {
        for(k=j+1; k<row.length && row[k]===row[j]; k++);
        if (row[j]!=='.') rect((j-row.length/2)*size,.098+(icon.length/2-i)*size,(k-j)*size,size,paint[row[j]]);
      }
    });
    const px=Math.min(.024,.666/(4*title.length-1)), py=.03;
    [...title].forEach((c,i)=>[...strokes[c]].forEach((bits,j)=>{
      for(let k=0;k<3;k++) if (bits & (4>>k)) rect((4*i+k-(4*title.length-1)/2)*px,-.155-j*py,px,py,ink);
    }));
  }));
  const highlight=screen(model(({quad})=>{
    band(quad,rim(.99,-.017),rim(.908,.004),0xffec8e);
    band(quad,rim(.91,.004),rim(.866,.005),0xfffcef);
  }));
  return {body,carving,highlight,normal:key.normal};
}

// Trace the cradle around the staggered bottom row. Sample the arc at
// each step so the outside shoulders stay on the wall, even at the lip.
function cradle(texture,focused) {
  return stoneMesh(texture,({quad})=>{
    const rows=focused ? [[.355,2.09],[.49,2.25]] :
      [[-1.38,1.65],[-1.25,1.82],[-.59,1.82],[-.49,1.91],[-.49,2.14],[-.38,2.25],[0,2.25],[.49,2.25]];
    rows.push([.87,2.25],[1.22,2.25],[1.38,2.09]);
    const at=(j,w,v,d)=>boardSurface((2*j/14-1)*w,v,d);
    for(let i=1;i<rows.length;i++) {
      const [v,w]=rows[i-1],[y,b]=rows[i];
      for(let j=0;j<14;j++) {
        quad(at(j,b,y,.055),at(j+1,b,y,.055),at(j+1,w,v,.055),at(j,w,v,.055),0x363947);
        for(const k of [0,rows.length-1]) if (i===(k||1)) {
          const [h,l]=rows[k];
          quad(at(j,l,h,.055),at(j+1,l,h,.055),at(j+1,l+.04,h+(k?.06:-.06),-.02),at(j,l+.04,h+(k?.06:-.06),-.02),k ? 0xcac0a2 : 0x625969);
        }
      }
      for(const a of [-1,1]) quad(boardSurface(a*w,v,.055),boardSurface(a*b,y,.055),
        boardSurface(a*(b+.06),y,-.02),boardSurface(a*(w+.06),v,-.02),0x948c89);
    }
  });
}

export function stoneBoard(texture) {
  const stones=boardIds.map(id=>({id,...plate(boardKeys[id],texture)}));
  const full=cradle(texture,false), row=cradle(texture,true);
  return (draw,focused,active,ready,lift,gap)=>{
    if (gap>=1) return;
    // Recess the slab before the leaves part. The entrance is centred on
    // the palm, so walking straight ahead takes you through it.
    const sink=gap*.4;
    const [nx,ny,nz]=boardKeys.jungle.normal;
    draw(focused ? row : full,-nx*sink,-ny*sink,-nz*sink);
    for(const {id,body,carving,highlight,normal:n} of stones) {
      if (focused && !travelKey(id)) continue;
      const enabled=boardEnabled(id,focused,active), hot=enabled && id===ready;
      const d=(hot ? lift : 0)-sink;
      const x=n[0]*d,y=n[1]*d,z=n[2]*d;
      draw(body,x,y,z);
      if (enabled) draw(carving,x,y,z);
      if (hot) draw(highlight,x,y,z);
    }
  };
}
