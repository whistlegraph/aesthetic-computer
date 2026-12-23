// World coordinates, in metres. In the landing you face north (+z) on
// arrival. The palm trail is on your left (+x). Both the drawing and the
// collision mesh use these same openings. No destination is a screen.
export const LANDING = 'landing', PLAYROOMS = 'playrooms';
export const COURTS = Object.freeze({
  saber:'raxette-court', rocket:'rocket-court',
  'flying-heads':'heads-court', flower:'flower-court',
});
const games = new Map(Object.entries(COURTS).map(([game,key])=>[key,game]));
export const courtGame = key => games.get(key);
export const sideBowl = key => key===PLAYROOMS || games.has(key);
export const walkRoom = key => key===LANDING || sideBowl(key);
export const publicWalk = key => key==='origin' || walkRoom(key);
export function playsAt(key,stone) {
  if (key===PLAYROOMS || key===LANDING) return false;
  if (games.has(key)) return games.get(key)===stone;
  return key!=='origin' || stone==='soccer' || stone==='obby' || stone==='campfire' || stone==='training';
}
export const LANDING_HALF=18;
export const ENTRY_Z=-14;
export const archHeight=3.4;
export const archWidth=3.2;
export const courtHeight=4.1; // the walk on the lip of a court
// Each island faces its incoming arch from positive z. Doors in the
// landing face the path. That single rotation also turns buffered inputs.
const gate=(x,z,quarter,colour,width=archWidth,height=archHeight)=>
  Object.freeze({x,z,bearing:quarter*Math.PI/2,colour,width,height});
export const gates=Object.freeze({
  // The four bays face a common spectator walk, behind the red arch.
  saber:gate(0,6,0,0xd9694b,5.8,4.3),
  rocket:gate(7,8,0,0xc86b38,4.1),
  'flying-heads':gate(13,6,1,0x586dad,4.1),
  flower:gate(-7,8,0,0xd96189,4.1),
  // Two short walks lead off into the trees.
  jungle:gate(12,-6,1,0x307e57,4),
  drawing:gate(11,0,1,0x8e55a5),
  // Walk across the bridge to the streets and the stairs of the mills.
  foundry:gate(-16,-4,-1,0xaf5b35),
  'foundry-zombies':gate(-16,-8,-1,0x5b7948),
  silt:gate(-16,.4,-1,0x46799a),
  'silt-zombies':gate(-16,4.5,-1,0x48667b),
  'blackout':gate(-12,9,0,0x63557d),
  playrooms:gate(-7.6,-11,-1,0xe89e34,3.6),
});
export const BACK=Object.freeze({x:0,z:ENTRY_Z,bearing:Math.PI,colour:0xdd8e78,width:4.4,height:3.6});
export const landingSpawn = seat => ({
  x:((seat%4)-1.5)*1.24,z:ENTRY_Z+2.45+1.2*Math.floor(seat/4),yaw:0,pitch:0,
});
// Boxes double as the cut stone under the planting and the ends of
// the bridge. The arch jambs leave more than a body-width on each side.
export function landingBlocks() {
  const out=[];
  const add=(x,z,w,h,d,kind='planter')=>out.push({
    type:"box",xMin:x-w/2,xMax:x+w/2,yMin:0,yMax:h,zMin:z-d/2,zMax:z+d/2,landing:kind,
  });
  for (const site of [BACK,...Object.values(gates)]) {
    const {x,z,bearing,width,height}=site;
    const nx=Math.round(Math.sin(bearing)), nz=Math.round(Math.cos(bearing));
    for (const k of [-1,1]) {
      const dx=k*(width/2+.25);
      add(x+dx*nz,z-dx*nx,.56,height,.56,'pier');
    }
    // A backstop keeps a full room from swallowing a visitor. Push into
    // it once, or walk away and try again. It lies behind the view.
    add(x+nx*.57,z+nz*.57,nx ? .28 : width+.52,height,nz ? .28 : width+.52,'back');
  }
  for (const x of [-4.45,4.45]) add(x,.3,1.1,4.1,1.26,'arch');
  for (const z of [-8.12,-3.85]) add(-8.45,z,5.3,1.05,.32,'bridge');
  add(5,-10.45,3.1,.63,3.1);
  add(6.5,-1.8,3.2,.65,2.2);
  add(-5.8,-.9,2.5,.67,2.8);
  add(-4.78,-12.38,1.36,1.86,1.07,'cabinet');
  add(1.95,-10.52,.7,.31,.7,'pot');
  for (const [x,z,w,d] of [[0,11,36,.5],[0,-15.6,36,.5],[-17.5,-2,.5,28],[14.4,-2,.5,28]])
    add(x,z,w,4,d,'garden');
  return out;
}
export const landingWalls=Object.freeze(landingBlocks());
