export function skimboardGeometry({quad}) {
  // A continuous orange rail and a centre stripe follow the upturned nose.
  const cuts = [-1,-.8,-.13,.13,.8,1];
  const colors = [0xff5726,0xffedc4,0x00afb5,0xffedc4,0xff5726];
  function row(i, y) {
    const t = i/8-1, w = .34*Math.sqrt(1-.98*t*t)*(1-.12*t);
    return cuts.map(u => [u*w, y + (.075+.04*t)*t**4, .88*t]);
  }
  let a = row(0,0), b = row(0,-.065);
  quad(b[0],b[5],a[5],a[0],0xff5726);
  for (let i=1;i<=16;i++) {
    const c = row(i,0), d = row(i,-.065);
    for (let j=0;j<5;j++) quad(a[j],a[j+1],c[j+1],c[j],colors[j]);
    quad(d[0],d[5],b[5],b[0],0x008e99);
    quad(a[0],c[0],d[0],b[0],0xff5726);
    quad(a[5],b[5],d[5],c[5],0xff5726);
    a=c; b=d;
  }
  quad(a[0],a[5],b[5],b[0],0xff5726);
}

export function rowboatGeometry({quad,box}) {
    const rim=[[-0.38,-0.54],[0,-0.92],[0.38,-0.54],[0.38,0.53],[0,0.92],[-0.38,0.53]];
    for (let i=0;i<rim.length;i++) {
      const [x,z]=rim[i],[xx,zz]=rim[(i+1)%rim.length];
      quad([x,0.25,z],[xx,0.25,zz],[xx*0.62,-0.11,zz*0.8],[x*0.62,-0.11,z*0.8],i%2?0xe0904b:0xb66a3e);
    }
    box(0,0.03,0,0.53,0.08,1.22,0x5b4235);
    for (const z of [-0.34,0.32]) box(0,0.17,z,0.71,0.07,0.16,0xe6c18c);
}

export function rideSource(type) {
  if (type !== 'rowboat') return null;
  const rows=['; Rowboat'];
  const write=(ink,op,values)=>{
    rows.push('(ink '+[(ink>>16)&255,(ink>>8)&255,ink&255].join(' ')+')');
    rows.push('('+op+' '+values.map(v=>Number(v.toFixed(4))).join(' ')+')');
  };
  const box=(x,y,z,w,h,d,ink)=>write(ink,'slab',[x-w/2,y-h/2,z-d/2,x+w/2,y+h/2,z+d/2]);
  rowboatGeometry({box,quad:(a,b,c,d,ink)=>write(ink,'quad',[...a,...b,...c,...d])});
  return rows.join('\n');
}
