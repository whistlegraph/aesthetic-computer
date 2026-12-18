// The lettering, silhouettes and backgrounds use the same 256-unit square
// in a full-window .oskie player, on the stone and in a spectator's preview.
const letters={
  A:'0e11111f111111',B:'1e11111e11111e',C:'0f10101010100f',D:'1e11111111111e',
  E:'1f10101e10101f',F:'1f10101e101010',G:'0f10101711110f',H:'1111111f111111',
  I:'0e04040404040e',J:'0702020212120c',K:'11121418141211',L:'1010101010101f',
  M:'111b1515111111',N:'11191515151311',O:'0e11111111110e',P:'1e11111e101010',
  Q:'0e11111115120d',R:'1e11111e141211',S:'0f10100e01011e',T:'1f040404040404',
  U:'1111111111110e',V:'111111110a0a04',W:'1111111515150a',X:'11110a040a1111',
  Y:'11110a04040404',Z:'1f01020408101f',0:'0e11131519110e',1:'040c040404040e',
  2:'1e01010e10101f',3:'1e01010e01011e',4:'02060a121f0202',5:'1f10101e01011e',
  6:'0e10101e11110e',7:'1f010204080808',8:'0e11110e11110e',9:'0e11110f01010e',
  '/':'01010204081010','+':'0004041f040400','-':'0000001f000000','!':'04040404040004',
  '.':'00000000000606','@':'0e11171717100f','_':'0000000000001f','?':'0e110102040004',
  a:'00000e010f110f',b:'10101e1111111e',c:'00000e1110100f',d:'01010f1111110f',
  e:'00000e111f100e',f:'0608081c080808',g:'00000f110f010e',h:'10101e11111111',
  i:'04000c0404040e',j:'0200060202120c',k:'10101214181412',l:'0c04040404040e',
  m:'00001a15151515',n:'00001e11111111',o:'00000e1111110e',p:'00001e111e1010',
  q:'00000f110f0101',r:'00001619101010',s:'00000f100e011e',t:'08081e08080906',
  u:'0000111111110f',v:'00001111110a04',w:'0000111115150a',x:'0000110a040a11',
  y:'000011110f010e',z:'00001f0204081f',
};
const glyphs=new Map();
for (const [ch,hex] of Object.entries(letters)) {
  const runs=[];
  for (let y=0;y<7;y++) {
    const row=parseInt(hex.slice(y*2,y*2+2),16);
    for (let i=0;i<5;) {
      if (!(row & (16>>i))) { i++; continue; }
      const start=i++;
      while (row & (16>>i)) i++;
      runs.push([start,y,i-start]);
    }
  }
  glyphs.set(ch,runs);
}
export const ink=0x130e2b, milk=0xfff8df, gold=0xffe45b, coral=0xff455d;
export function brush(api) {
  const {width,height}=api.view();
  const k=Math.min(width,height)/256;
  const X=x=>(width-256*k)/2+Math.round(x)*k, Y=y=>(height-256*k)/2+Math.round(y)*k;
  const box=(x,y,w,h,c)=>api.box(X(x),Y(y),Math.max(1,Math.round(w))*k,Math.max(1,Math.round(h))*k,c>>16,c>>8&255,c&255);
  const dot=(x,y,r,c)=>api.circle(X(x),Y(y),Math.max(.5,r)*k,c>>16,c>>8&255,c&255);
  const line=(x,y,u,v,w,c)=>api.line(X(x),Y(y),X(u),Y(v),w*k,c>>16,c>>8&255,c&255);
  const tri=(x,y,u,v,a,b,c)=>api.triangle(X(x),Y(y),X(u),Y(v),X(a),Y(b),c>>16,c>>8&255,c&255);
  function quad(a,b,c,d,col) {
    tri(a.x,a.y,b.x,b.y,c.x,c.y,col);
    tri(a.x,a.y,c.x,c.y,d.x,d.y,col);
  }
  function oval(x,y,w,h,c) {
    if (w<h) line(x,y-h+w,x,y+h-w,w*2,c);
    else line(x-w+h,y,x+w-h,y,h*2,c);
    const r=Math.min(w,h);
    if (w<=h) { dot(x,y-h+r,r,c); dot(x,y+h-r,r,c); }
    else { dot(x-w+r,y,r,c); dot(x+w-r,y,r,c); }
  }
  function star(x,y,r,c) {
    box(x-r,y-1,2*r+1,3,c);
    box(x-1,y-r,3,2*r+1,c);
    if (r>4) box(x-2,y-2,5,5,c);
  }
  function text(str,x,y,k,c,{align='center',fat=0,arc=0}={}) {
    str=String(str);
    if (!str.startsWith('@')) str=str.toUpperCase();
    const length=(str.length*6-1)*k;
    if (align!=='left') x-=align==='right' ? length : length/2;
    for (let i=0;i<str.length;i++) {
      const lift=arc*((i+.5)/str.length-.5)**2;
      const letter=glyphs.get(str[i]);
      if (letter) for (const [a,b,w] of letter)
        box(x+(a+6*i)*k-fat,y+b*k+lift-fat,w*k+fat*2,k+fat*2,c);
    }
  }
  const cols=Math.min(512,Math.round(width/k)),rows=Math.min(512,Math.round(height/k));
  function bitmap(pixels) {
    const x=(width-cols*k)/2,y=(height-rows*k)/2;
    if (api.bitmap) return api.bitmap(pixels,cols,rows,x,y,cols*k,rows*k);
    // Older offline players have only vector primitives. Send runs of
    // equal colour instead of asking them to draw one box per pixel.
    const raw=new Uint32Array(pixels.buffer,pixels.byteOffset,cols*rows);
    for(let j=0;j<rows;j++) for(let i=0;i<cols;) {
      const at=j*cols+i, c=raw[at], start=i++;
      while(i<cols && raw[j*cols+i]===c) i++;
      api.box(x+start*k,y+j*k,(i-start)*k+.25,k+.25,pixels[at*4],pixels[at*4+1],pixels[at*4+2]);
    }
  }
  return {box,dot,line,tri,quad,oval,star,text,cols,rows,bitmap};
}
