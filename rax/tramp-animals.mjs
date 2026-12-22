// Little animals on the spring cloth. A dot lets the KidLisp show through.
// Each design faces the letter to its left. Paint runs, so the same stencil
// fits the cloth's pixels and the much smaller word above the rider.
const ink = {
  '#':0x1b1039, w:0xfffdf1, a:0xffe5b4, y:0xffe454, o:0xff9631, r:0xff5043,
  h:0xc32b55, p:0xff85bc, m:0xf345a6, f:0xffbda1, t:0xc77643, d:0x783b42,
  g:0x33db95, l:0xc4fa57, c:0x69f8fb, b:0x4994ff, n:0x394baf, v:0xae71fa,
  i:0xe3d6ff, s:0xa2a1ce, j:0x646096,
};

const animals = {
  ant: `
..y....y
...o..o
...roorr
..rooorrr....oooo
.rrwwrrorr..rowwrr
.rw##wrroorrrrrrrrh
.rw##wrrroorrrrrooh
.rrrrrrhrhrh.rrrhh
..rhhrh.rrr...hhh
....hh.r.r.r
......r..r..r
.....yy.yy..yy`,
  bat: `
.......v.....v
..vv..vpv...vpv..vv
.vv...vppvvvppv...vv
vnnv..vvvvvvvvv..vnnv
vnjnvvvwwvvvwwvvvnjnv
nnjjnnvw#vvv#wvnnjjnn
n.jjnjvpp###ppvjnnj.n
...nnnnvvw#wvvnnnn
...n..nnnvvvnnn..n
.......njvvvjn
........njjjn
........y...y`,
  cat: `
.o..........o
.oo........oo
.opo......opo
.oppoooooppo
.oooototoooo
oooooootooooo
oo##ooooo##oo
yo##owwwo##oy
oopoww#wwopoo
wwoow#o#wooww
.wwowwwwwoww
..oowwwwwoo
....ttttt`,
  duck: `
.....yyyy
....ywwyyy
...yyyyyyyy
...y##yyyyy
.ooy##yyyyy
oooyyyyyyy.....y
.rryyyyyy....yyo
....yyyyyyyyyyo
...yyyywwwwwyyo
...yyyyyaaaayo
...ayyyyyyyyo
....aaayyyyo
......o..o
....ooo.oo`,
  eel: `
....gglllg
...gggggggg
..gcwwgggllg
.gc##wggggglg
.gc##wggccggg...l
.glggggggccgg...lg
..###g..gcggg..glg
...cc...ggggg.ggg
........gggggggcg
...g....gcggggcc
....gggggggccc
.....ccccccc`,
  fish: `
.......ooorr
......oyoor
....yywooorr...o
...yoyywoowor.oo
..oywwowoowwoooo
.oyw##oyooywoyyo
owyw##ooooowooy
.oyyooowooowoyyo
..ooyyywwowo.ooo
....oooyooo...oo
......orr......o
.......r`,
  goat: `
....a......a
...aa......aa
...at......ta
...tt.wwww.tt
wwwwwwwwwwwwwwww
wppwwiawwaiwwppw
.wwwwwwwwwwwwww
...ww##ww##ww
...ww##ww##ww
...wwwaaaawww
....wwf##fww
.....wffffw
......wwww
......iww
.......w`,
  hen: `
......r.r
.....rrrrr
....hrrrrrh
....wwwwww
...www#wwwi..ww
..ooww#wwww.wwww
.ooowwwwwwwwiiww
...rrwwwiiwwwww
...hrwwwiiiiiwi
....wwwwwwiiii
.....iwwwwwwi
......iiiiii
.......o..o
.....ooo.oo`,
  ibis: `
.....rrrr
....rrwwrr
....r#rrrr
..ooo#rrrh
.o...rrrh
o.....rrh
o....rrr....rr
.....rrrrrrrrrh
.....rrppppprrhh
......rrrpppphh##
.......rhhhhhh..#
........o..o
........o..o
........o..o
......ooo.oo`,
  jay: `
.........b
.......bb
.....cbbbn
....cbbbbbn
....bwwbnbn
...bw##nbbn
.###w##nnbn
..nwww#bbbn
....ww#bccbn...b
....n##bbnbbn.bbn
....wwwnbbnbbbnn
.....wwwinnbnnbn
......wwiinn..nnn
.......t.t.....nn
......tt.tt`,
  kiwi: `
.........tttt
........taattt
.......tatttttt
.....ttttttttttd
....tatwtttattdd
....tt##ttattddd
...yyttttttttddd
..y..tttattddddd
.y....ttttddddd
y......ddddd.d
........o..o
.......oo.oo`,
  lion: `
.....ooorrr
..orrrroorrrro
.rryyrroooryyrr
.ryttyyyyyttyrr
.rrtyyyyyyytrrr
orryyyyyyyyyyrro
orr##yyyyyy##rro
rry##yaaaay##yrr
rryyaa####aayyrr
.rryaaa##aaayrr
.rrryaa##aayrrr
..rrryyyyyyrrr
....rrrrrrrr
......roor`,
  mouse: `
..sss......sss
.sppps....sppps
sppppps..sppppps
sppppssissspppps
spppsiiiiissppps
.sssiiiiiiissss
..ssi##ii##iss
...si##ii##is
...siwwwwwwis
.wwiwwwppwwwiww
...ssww##wwss
..ww.swwwws.ww
......ssss`,
  newt: `
.........g.....g
...gg..ggg....gg
..glgg.g.....gg
.gw##lgggg..ggg
glw##lgllgg.gg
ggllgggllgggg
.gggggaaagggg
....gggggggg
....g.g...gg
...gg.gg..g.g
.........gg.gg`,
  ox: `
a..............a
a..............a
aa....tttt....aa
.aaattttttttaaa
..aatdttttdtaa
ttttddttttddtttt
.dt##tttttt##td
..t##tttttt##t
..tttfaaaafftt
..ttffddddfftt
...dfdffffdfd
....dfyyyyfd
.....dy..yd
.......yy`,
  pig: `
..ppp......ppp
.pppppppppppppp
.pmmpppffpppmmp
.pmpppffpppppmp
..pppppppppppp
..pp##pppp##pp
..pp##pppp##pp
.pppppmmmmppppp
.ppmpmfppfmpmpp
..pppm#pp#mppp
..ppppmmmmpppp
....mppppppm
......mmmm`,
  quail: `
...dd
..dddt
.....d
.....aaa
...aaattt
..awwwdddd
..td#daatd
.oaddddddt...dt
..tawwwaaaattdd
...tdtttattatd
...tttattatdtd
....taataatdd
.....aatttdd
.......o.o
......oo.oo`,
  rat: `
.........jj
........jppj
........jppj..jj
......ssjjjjjjjj
.....ssjssjjjjjjj
...ssi##ssjjsjjjj...p
..sssj##ssssssjjjj..p
.ppssssswwwwssjjjj.pp
.pmwwwwwwwwwwwjjjjp
....www..wwwwwwwj
....pp...p....pp`,
  seal: `
....iiiii
...iwwwwwii
..iwwwwwwwii
..w##www##wi
..w##www##wi
..www###wwii
sswwww#wwwiiss...i
..sww#i#wwis....ii
ss.iiiiiiis.ss.iis
....iwwwwwii..iii
...iiwwwwwiiiiiisii
...iiwwwsswiiissss
....iiiissiiiss
......ssiiiss`,
  tiger: `
.oo..........oo
oaaoot####tooaao
oaaootoryyotoaao
.o#oooo##oooo#o
..ooowwoowwooo
.#oo##woow##oo#
.ooowwwoowwwooo
.#oooww##wwooo#
.ooaww####wwaoo
..#wwww##wwww#
..owww#ww#wwwo
....wwwwwwww
......aaaa`,
  urchin: `
.......v
...v...v...v
...vv.vvv.vv
.v.vvmvmvmvv.v
..vvvmvmvmvvv
.vvmvvvvvvvmvv
...vvwwvwwvv
vvvmv##v##vmvvv
..vvm#vvv#mvv
.vvmvv###vvmvv
..vvvmmmmmvvv
.vv.vvvvvvv.vv
...vv.v.v.vv
...v..v.v..v`,
  viper: `
.....gllllg
....gllyyllg
...ggggllgggg
...gyyggggyyg
...gy#yggyy#g
...gllggggllg
....glgggglg
.....yy##yy
..r..wwrww
...rr.rgg
.r...r.glggg
....ggglgggllg
...glgglggglgg
....ggggggggg`,
  wolf: `
ss............ss
sss..........sss
spps........spps
jpppsssssssspppj
jppssjjssjjssppj
.jsssjssssjsssj
..sswwjssjwwss
.jss##wssw##ssj
.sswwwwsswwwwss
jsswwwiwwiwwwssj
..wwww####wwww
.wwiiww##wwiiww
...jiiwwwwiij
.....jiiiiij
.......jj`,
  fox: `
##............##
#oo..........oo#
.owoo......oowo
.owwooooooowwo
.owwooyyyoowwo
..oooooyyoooo
.o##ooooooo##o
.o##ooooooo##o
wooowwoooowwoow
.wwwwwyoywwwww
..wwww###wwww
....www#www
......www`,
  yak: `
.a............a
aa............aa
.aaa........aaa
..aattttttttaa
..ttdtdtdtdttt
.tttdttdttdtttt
dttdttdttdttdttd
dtdtwwttttwwtdtd
ddtd##dttd##dtdd
.tdddttddttdddt
.dtdttaaaaattdd
..ddtaa##aaatd
..dtdaaaaaadtd
...d.dttttd.d
......d..d`,
  zebra: `
....###.www
ww.###.w#ww
w#ww#ww#ww
.ww##wwww#j
..w#w#ww#ww
..wwwww#ww#j
.w##ww#ww#ww
.w##w#ww#ww#j
.wwwwww#www##
.jjjjjwww#ww##
jj#jj#jj#www##
jjjjjjjjwww#j
.jjwwjj.ww#ww
..jjjj...www`,
};

const stencils = new Map();
export function animalSprite(name) {
  if (stencils.has(name)) return stencils.get(name);
  const rows = animals[name].trim().split('\n');
  const width = Math.max(...rows.map(r=>r.length))+2, height = rows.length+2;
  const runs = [];
  // A one-pixel outline, including the gaps between legs and antennae.
  const cell = (x,y) => ink[rows[y-1]?.[x-1]];
  for (let y=0;y<height;y++) {
    let last;
    for (let x=0;x<width;x++) {
      const color = cell(x,y) ?? ((cell(x-1,y)||cell(x+1,y)||cell(x,y-1)||cell(x,y+1)) && ink['#']);
      if (color!=null) {
        if (color===last) runs.at(-1)[2]++;
        else runs.push([x,y,1,color]);
      }
      last = color;
    }
  }
  function draw(box, cx, foot, scale, flip=false, squash=0) {
    const left = Math.round(cx-width*scale/2), h = height*scale;
    const row = i => foot-h+Math.round(i*scale+squash*(height-i)/height);
    for (const [x,y,w,color] of runs) {
      const tall = row(y+1)-row(y);
      if (tall>0) box(left+(flip ? width-x-w : x)*scale,row(y),w*scale,tall,color);
    }
  }
  const sprite = {width,height,draw};
  stencils.set(name,sprite);
  return sprite;
}
