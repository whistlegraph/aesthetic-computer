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
export const rack = [
  ...Object.entries(shirts).map(([color,shirt])=>({...shirt,color,sku:color,cents:gibT.cents})),
  // Printful US default placements, checked 2026-12-17. Dimensions include
  // bleed. Leave printfile unset until a new variant is approved for sale.
  { name:'Gaming pad', detail:'Stitched edges', size:'36 x 18 in', hex:'#191435', catalog:583, sku:'gaming', variant:14942, printfile:293, width:10950, height:5550, cents:4000 },
  { name:'Desk mat', detail:'Rubber base', size:'32 x 16 in', hex:'#173b39', catalog:853, sku:'desk', variant:22327, printfile:757, width:9921, height:5197, cents:3500 },
  { name:'Holo sticker', detail:'Indoor vinyl', size:'4 x 4 in', hex:'#c4aaff', catalog:673, sku:'holo', variant:16706, printfile:184, width:1200, height:1200, cents:1200 },
  { name:'Laptop sleeve', detail:'Padded neoprene', size:'15 in', hex:'#351944', catalog:394, sku:'sleeve', variant:10985, printfile:207, width:2325, height:1800, cents:4500 },
  { name:'Mouse pad', detail:'Rubber base', size:'8.7 x 7.1 in', hex:'#2b203d', catalog:518, sku:'mouse', variant:13097, printfile:265, width:2700, height:2250, cents:2200 },
  { name:'Coaster', detail:'Gloss / cork back', size:'3.74 in', hex:'#503427', catalog:611, sku:'coaster', variant:15662, printfile:358, width:1181, height:1181, cents:1500 },
  { name:'Matte print', detail:'189 gsm paper', size:'12 x 12 in', hex:'#120d1c', catalog:1, sku:'art', variant:4464, printfile:12, width:3600, height:3600, sourceWidth:1800, cents:2400 },
].map(item=>item.color?item:{...item,aspect:item.width/item.height});

export const product = sku => rack.find(item=>item.sku===sku);
export const orderable = item => !!(item?.color || (item?.variant && item.printfile));
// Before gear went on sale the phone could save a 960px sample. A sample
// has no printfile and must never become an order after a deploy.
export const printable = (item,record) => !!record && orderable(item) &&
  item.sku === (record.color ?? 'black') && (!!item.color ||
    (record.variant === item.variant && record.printfile === item.printfile));
export const oneSize = 'OS';
export const validSize = (item,size) => typeof size==='string' && orderable(item) && (item.color ? Object.hasOwn(item.variants,size) : size===oneSize);
export const gearWidth = item => Math.min(item.width,orderable(item) ? (item.sourceWidth ?? 2048) : 960);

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
  const {hex}=shirts[color];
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
