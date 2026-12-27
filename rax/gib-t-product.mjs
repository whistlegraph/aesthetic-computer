// Printful 71, Bella + Canvas 3001. All sizes use front printfile 1.
export const gibT = Object.freeze({
  cents: 3000,
  variants: Object.freeze({ XS:9527, S:4016, M:4017, L:4018, XL:4019, '2XL':4020, '3XL':5295, '4XL':5310, '5XL':12871 }),
  width: 1800, height: 2400, dpi: 150,
});

// Printful catalog 71, US DTG. Black remains the default for existing orders.
export const shirts = {
  royal:{ name:'True Royal', hex:'#01408d', variants:{XS:9558,S:4171,M:4172,L:4173,XL:4174,'2XL':4175,'3XL':5307,'4XL':5322,'5XL':52814} },
  ash:{ name:'Athletic Heather', hex:'#cececc', variants:{XS:9561,S:6948,M:6949,L:6950,XL:6951,'2XL':6952,'3XL':6953,'4XL':6954,'5XL':12876} },
  red:{ name:'Red', hex:'#d0071e', variants:{XS:9552,S:4141,M:4142,L:4143,XL:4144,'2XL':4145,'3XL':5304,'4XL':5319,'5XL':12877} },
  black:{ name:'Black', hex:'#0c0c0c', variants:gibT.variants },
};
// The five most visited players with a cut of hair of their own (hair.mjs and
// view.mjs rigidCuts), by visits over the 35 days to 2026-12-26. The key is
// signed into the checkout, so keep it to twelve lower-case letters. Without
// `colors` (saved at that date) a player wears the seat colour, as in a room.
// `sale` waits for each player's own yes: until then the shirt is virtual only.
const tee=(handle,shirt,seat,{sale=false,colors}={})=>({...shirts[shirt],shade:shirts[shirt].name,name:'@'+handle+' tee',
  tee:true,sale,handle,seat,
  colors:colors?.map(c=>({r:c>>16,g:c>>8&255,b:c&255})),color:handle.toLowerCase(),sku:handle.toLowerCase(),cents:gibT.cents});
const tees = [
  tee('jeffrey','black',0,{sale:true,colors:[0x77bb41,0xf5ec00,0xf5ec00,0xfffc41,0xc3d117,0x669c35,0x263e0f,0xfec700]}),
  tee('cheese','royal',2),
  tee('Lenko','red',1),
  tee('ouchjake','black',4),
  tee('holybeavis','royal',5),
];
// Keep the full catalog for signed checkout links, paid orders and print
// files. Only the rack and its shirt colors can start a new sale.
export const catalog = [
  ...Object.entries(shirts).map(([color,shirt])=>({...shirt,color,sku:color,cents:gibT.cents})),
  ...tees,
  // Printful US default placements, checked 2026-12-17. Dimensions include
  // bleed. Leave printfile unset until a new variant is approved for sale.
  { name:'Gaming pad', detail:'Stitched edges', size:'36 x 18 in', hex:'#191435', catalog:583, sku:'gaming', variant:14942, printfile:293, width:10950, height:5550, cents:4000 },
  { name:'Desk mat', detail:'Rubber base', size:'32 x 16 in', hex:'#173b39', catalog:853, sku:'desk', variant:22327, printfile:757, width:9921, height:5197, cents:3500 },
  { name:'Holo sticker', detail:'Indoor vinyl', size:'4 x 4 in', hex:'#c4aaff', catalog:673, sku:'holo', variant:16706, printfile:184, width:1200, height:1200, cents:1200 },
  { name:'Laptop sleeve', detail:'Padded neoprene', size:'15 in', hex:'#351944', catalog:394, sku:'sleeve', variant:10985, printfile:207, width:2325, height:1800, cents:4500 },
  { name:'Mouse pad', detail:'Rubber base', size:'8.7 x 7.1 in', hex:'#2b203d', catalog:518, sku:'mouse', variant:13097, printfile:265, width:2700, height:2250, cents:2200 },
  { name:'Coaster', detail:'Gloss / cork back', size:'3.74 in', hex:'#503427', catalog:611, sku:'coaster', variant:15662, printfile:358, width:1181, height:1181, cents:1500 },
  { name:'Matte print', detail:'189 gsm paper', size:'12 x 12 in', hex:'#120d1c', catalog:1, sku:'art', variant:4464, printfile:12, width:3600, height:3600, sourceWidth:1800, cents:2400 },
  // Named placements on a single item all take the same approved panel.
  // Greeting cards leave both inside panels and the back blank.
  { name:'Magnet', detail:'Matte die-cut', size:'4 x 4 in', hex:'#6cf1d7', section:'Stickers', catalog:656, sku:'magnet', variant:16367, printfile:184, width:1200, height:1200, cents:1200, cut:true },
  { name:'Vinyl sticker', detail:'Kiss-cut vinyl', size:'4 x 4 in', hex:'#fe8db4', section:'Stickers', catalog:358, sku:'sticker', variant:10164, printfile:184, width:1200, height:1200, cents:1000, cut:true },
  { name:'Die-cut sticker', detail:'Matte vinyl', size:'2 x 2 in', hex:'#b595ff', section:'Stickers', catalog:957, sku:'diecut', variant:24964, printfile:1297, width:600, height:600, cents:1200, placements:['front'], cut:true },
  { name:'Sticker sheet', detail:'6 kiss-cut stickers', size:'5.83 x 8.27 in', hex:'#a1f7cf', section:'Stickers', catalog:505, sku:'sheet', variant:12917, printfile:256, width:1750, height:2482, cents:1400, cut:true },
  { name:'5 pin buttons', detail:'Matching set', size:'2.25 in each', hex:'#ffc55b', section:'Stickers', catalog:660, sku:'pins', variant:16412, printfile:418, width:787, height:787, cents:1900, placements:['front','first','second','third','fourth'] },
  { name:'Postcard', detail:'Single sided', size:'4 x 6 in', hex:'#291942', section:'Paper', catalog:433, sku:'postcard', variant:11513, printfile:226, width:1842, height:1240, cents:900 },
  { name:'Greeting card', detail:'Blank with envelope', size:'4 x 6 in', hex:'#411837', section:'Paper', catalog:568, sku:'card', variant:14457, printfile:226, width:1842, height:1240, cents:1000, placements:['front'] },
  { name:'Notebook', detail:'Both covers / spiral', size:'5.5 x 8.5 in', hex:'#18233e', section:'Paper', catalog:474, sku:'notebook', variant:12141, printfile:242, width:1725, height:2625, cents:2400, placements:['front','back'] },
  { name:'Luggage tag', detail:'Acrylic with strap', size:'2.4 x 4 in', hex:'#242141', section:'Paper', catalog:938, sku:'tag', variant:23889, printfile:1439, width:750, height:1237, cents:2600 },
  { name:'Playing cards', detail:'Clear case', size:'52 cards + 2 jokers', hex:'#1d1237', section:'Games', catalog:1425, sku:'deck', variant:44154, printfile:1436, width:775, height:1125, cents:2800, placements:['front'] },
  { name:'Jigsaw puzzle', detail:'10.62 x 13.62 in', size:'252 pieces', hex:'#2a1950', section:'Games', catalog:534, sku:'puzzle', variant:13431, printfile:276, width:4200, height:3300, cents:2800 },
  { name:'Puzzle in tin', detail:'10 x 8 in', size:'110 pieces', hex:'#142f40', section:'Games', catalog:906, sku:'tin', variant:23245, printfile:1249, width:2953, height:2350, cents:3500, placements:['front'] },
  { name:'White mug', detail:'Glossy ceramic', size:'11 oz', hex:'#ffffff', section:'Home', catalog:19, sku:'mug', variant:1320, printfile:43, width:2700, height:1050, cents:1800 },
  { name:'Black mug', detail:'Glossy ceramic', size:'11 oz', hex:'#111112', section:'Home', catalog:300, sku:'blackmug', variant:9323, printfile:307, width:2250, height:925, cents:2000 },
  { name:'Ornament', detail:'Acrylic / ribbon', size:'3 in circle', hex:'#192042', section:'Home', catalog:793, sku:'ornament', variant:20250, printfile:681, width:994, height:994, cents:1800 },
  { name:'Wall clock', detail:'1 AA not included', size:'10 in', hex:'#ffe7ad', section:'Home', catalog:1470, sku:'clock', variant:46082, printfile:1967, width:3000, height:3000, cents:5000, placements:['front'] },
  { name:'Canvas', detail:'1.25 in deep', size:'10 x 10 in', hex:'#211733', section:'Home', catalog:3, sku:'canvas', variant:19296, printfile:542, width:3900, height:3900, cents:3200 },
  { name:'Pillow', detail:'Both sides / insert', size:'14 x 14 in', hex:'#27184e', section:'Fabric', catalog:83, sku:'pillow', variant:49853, printfile:1701, width:2250, height:2250, cents:3200, placements:['front','back'], stitch:'black' },
  { name:'Throw blanket', detail:'Single sided', size:'30 x 40 in', hex:'#0c363b', section:'Fabric', catalog:395, sku:'blanket', variant:22609, printfile:1034, width:6450, height:4950, cents:4300 },
  { name:'Crew socks', detail:'US men 10-13', size:'Large / one pair', hex:'#162041', section:'Fabric', catalog:882, sku:'socks', variant:22788, printfile:842, width:1348, height:5595, cents:1700, placements:['leg_front_right','leg_front_left','leg_back_right','leg_back_left'] },
  { name:'Pennant', detail:'Dowel and twine', size:'18 x 21 in', hex:'#252255', section:'Flags', catalog:885, sku:'pennant', variant:22791, printfile:850, width:2925, height:3450, cents:3000, placements:['front'] },
  { name:'Garden flag', detail:'Both sides', size:'12 x 17 in', hex:'#102e36', section:'Flags', catalog:746, sku:'garden', variant:19211, printfile:612, width:4200, height:5700, cents:1900, placements:['front','back'] },
  { name:'Flag', detail:'Two grommets', size:'One size', hex:'#18112f', section:'Flags', catalog:490, sku:'flag', variant:12584, printfile:245, width:9150, height:5700, cents:3800, placements:['front'], stitch:'black' },
].map(item=>item.color?{...item,section:'Shirts'}:{section:'Gear',...item,aspect:item.width/item.height});

export const product = sku => catalog.find(item=>item.sku===sku);
export const handleTees = catalog.filter(item=>item.tee);
export const realTees = handleTees.filter(item=>item.sale);
// The same five to wear in rax, for bops. Nothing is printed, so no `color`.
export const TEE_COST = 16;
export const virtualTees = handleTees.map(({name,handle,seat,colors,hex,sku})=>
  ({name,handle,seat,colors,hex,tee:true,sku:'wear-'+sku,wear:sku}));
export const teeWorn = sku => virtualTees.find(item=>item.wear===sku);
export const shirtColors = catalog.filter(item=>item.color && !item.tee);
export const rack = [product('royal')];
export const shopName = item => item.color && !item.tee ? 'Gib T' : item.name;
const hasPrint = item => !!(item?.color || (item?.variant && item.printfile));
export const orderable = item => shirtColors.includes(item) || !!item?.sale && handleTees.includes(item);
// A purchase authorizes the exact panels and thread in its proof. Older
// one-panel items have no extra options and keep their existing grants.
export const panelKey = item => item.placements && JSON.stringify([item.placements,item.stitch,item.width,item.height]);
// Before gear went on sale the phone could save a 960px sample. A sample
// has no printfile and must never become an order after a deploy.
export const printable = (item,record) => !!record && hasPrint(item) &&
  item.sku === (record.color ?? 'black') && (!!item.color ||
    (record.variant === item.variant && record.printfile === item.printfile && record.panels === panelKey(item)));
export const oneSize = 'OS';
export const validSize = (item,size) => typeof size==='string' && hasPrint(item) && (item.color ? Object.hasOwn(item.variants,size) : size===oneSize);
// Keep both axes inside the upload budget, even on the tall sock panels.
export const gearWidth = item => Math.min(item.width,Math.floor(Math.min(1,item.aspect)*
  (hasPrint(item) ? (item.sourceWidth ?? 2048) : 960)));

// Use the whole frame. The top edge sits an inch below the top of the
// print area, with enough room for a tall phone frame below it.
export function placement(width, height) {
  const scale = Math.min(gibT.width / width, (gibT.height - gibT.dpi) / height);
  const w = Math.max(1, Math.round(width * scale)), h = Math.max(1, Math.round(height * scale));
  return { width:w, height:h, left:Math.floor((gibT.width-w)/2), top:gibT.dpi };
}

// The same flat proof in Midlife and at Stripe. Ten print pixels per unit.
export const proof = { size:480, left:150, top:96, width:180, height:240 };
export function shirtFor(color='black') {
  const {hex}=product(color);
  return `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 480 480" width="480" height="480">
  <defs>
    <linearGradient id="cotton" x2=".9" y2="1">
      <stop stop-color="#fff" stop-opacity=".21"/><stop offset=".27" stop-color="#fff" stop-opacity=".04"/>
      <stop offset=".6" stop-color="#fff" stop-opacity="0"/><stop offset="1" stop-color="#000" stop-opacity=".14"/>
    </linearGradient>
  </defs>
  <path fill="${hex}" stroke-opacity=".32" stroke="#090b0e" stroke-width="3" d="M188 31 Q240 51 292 31 L378 60 Q395 65 403 78 L471 178 L392 223 L380 197 L385 443 Q240 464 95 443 L100 197 L88 223 L9 178 L77 78 Q85 65 102 60Z"/>
  <path fill="url(#cotton)" stroke="none" stroke-width="3" d="M188 31 Q240 51 292 31 L378 60 Q395 65 403 78 L471 178 L392 223 L380 197 L385 443 Q240 464 95 443 L100 197 L88 223 L9 178 L77 78 Q85 65 102 60Z"/>
  <path fill="#07090c" d="M188 31 Q240 51 292 31 C281 81 199 81 188 31"/>
  <path fill="none" stroke="#fff" opacity=".23" stroke-width="5" d="M182 33 C197 88 283 88 298 33"/>
  <path fill="#07090c" opacity=".22" d="M100 197L86 132L89 72L103 152L130 259L105 215L109 339L95 443Z M380 197L394 132L391 72L377 152L350 259L375 215L371 339L385 443Z M95 443L145 373L113 438L201 440Z"/>
  <path fill="#fff" opacity=".09" d="M90 69L113 113L123 195Z M390 69L367 113L357 195Z M146 45L207 98L156 43Z M334 45L273 98L324 43Z M357 443L310 397L379 437Z"/>
  <path fill="none" stroke="#51545a" stroke-width="2" opacity=".56" d="M16 169L92 212 M464 169L388 212 M97 433Q240 454 383 433"/>
</svg>`;
}
// Older clients import the original black proof by name.
export const shirt = shirtFor();
