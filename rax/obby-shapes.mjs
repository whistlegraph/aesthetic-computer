// Each outline runs round the origin in order, starting at the front of
// the jump. The same fan of triangles supports feet, turf and the lantern.
const turn = Math.PI*2;
const petals = (count,cut) => Array.from({length:count*8},(_,j)=>
  1-cut*(1-Math.abs(Math.cos(Math.PI*j/8))));
const star = (count,inner) => Array.from({length:2*count},(_,j)=>j%2 ? inner : 1);
const curve = fn => Array.from({length:40},(_,j)=>fn(turn*j/40));

// Broad garden shapes give way to faceted shards. Each sample gives
// the distance to the rim as a fraction of the stone's radius.
const outlines = [
  petals(7,.27),                                               // daisy
  petals(4,.31),                                               // clover
  curve(a=>.82+.13*Math.cos(2*a)+.05*Math.sin(3*a)),          // leaf
  curve(a=>.82-.16*Math.cos(2*a)+.12*Math.sin(5*a)),          // wings
  curve(a=>.85+.13*Math.cos(3*a)),                            // rounded triangle
  petals(5,.24),                                               // blossom
  curve(a=>.86+.12*Math.cos(2*a)-.09*Math.cos(3*a)),          // pear
  [1,.84,.76,.96,.68,1,.77,.87,1,.8,.74,.99,.72,.96,.8,.86], // oak
  [1,.76,.94,.91,.68,.92,.8,.7,.99,.91,.68,.84],
  [1,.96,.81,.95,1,.96,.81,.95],                             // cut square
  [1,.81,.73,.99,.8,.78,.84,1,.77,.85],
  petals(3,.28),                                               // last bloom
  [1,.74,.87,1,.83,.78,.91],                                  // basalt
  [1,.77,1,.76,1,.77,1,.76],                                 // diamond
  [1,.92,.62,.97,.83,.68,.98,.95,.61,.94,.81,.64],
  [1,.84,1,.76,.96,.74],
  [1,.64,.86,.76,1,.83,.69,1,.85,.64,.8],
  star(5,.7),
  [1,.87,.7,.96,.7,1,.89,.7,.81,.72,.94,.88,.7,.96],
  [1,.99,.7,.9,.86,.7,1,.99,.7,.92,.86,.7],                 // blades
  [1,.73,.88,.7,1,.7,.83,.7,1],
  star(6,.7),
  [1,.7,.93,.7,.74,.98,.7,.85,.73,1,.7,.83,.7,.92,.7],
  star(4,.7),
  star(12,.79),                                                // sun
];

export function padOutline(i,radius,heading) {
  const profile = outlines[i];
  return profile.map((reach,j)=>{
    const a = heading-turn*j/profile.length;
    return [radius*reach*Math.sin(a),radius*reach*Math.cos(a)];
  });
}

// Follow the real perimeter so flowers and overhangs stop at the notches.
export function edgePoint(outline,t) {
  const u=t*outline.length, i=Math.floor(u);
  const [x,z]=outline[i%outline.length], [x1,z1]=outline[(i+1)%outline.length];
  return [x+(x1-x)*(u-i),z+(z1-z)*(u-i)];
}
