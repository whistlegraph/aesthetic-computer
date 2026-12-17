// Printful 71, Bella + Canvas 3001, black. All sizes use front printfile 1.
export const gibT = Object.freeze({
  cents: 3000,
  variants: Object.freeze({ XS:9527, S:4016, M:4017, L:4018, XL:4019, '2XL':4020, '3XL':5295, '4XL':5310, '5XL':12871 }),
  width: 1800, height: 2400, dpi: 150,
});

// Use the whole frame. The top edge sits an inch below the top of the
// print area, with enough room for a tall phone frame below it.
export function placement(width, height) {
  const scale = Math.min(gibT.width / width, (gibT.height - gibT.dpi) / height);
  const w = Math.max(1, Math.round(width * scale)), h = Math.max(1, Math.round(height * scale));
  return { width:w, height:h, left:Math.floor((gibT.width-w)/2), top:gibT.dpi };
}

// The same flat proof in Midlife and at Stripe. Ten print pixels per unit.
export const proof = { size:480, left:150, top:96, width:180, height:240 };
export const shirt = `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 480 480" width="480" height="480">
  <defs>
    <linearGradient id="cotton" x2=".9" y2="1">
      <stop stop-color="#37393e"/><stop offset=".27" stop-color="#191b20"/>
      <stop offset=".6" stop-color="#0b0d11"/><stop offset="1" stop-color="#25272c"/>
    </linearGradient>
  </defs>
  <path fill="url(#cotton)" stroke="#090b0e" stroke-width="3" d="M188 31 Q240 51 292 31 L378 60 Q395 65 403 78 L471 178 L392 223 L380 197 L385 443 Q240 464 95 443 L100 197 L88 223 L9 178 L77 78 Q85 65 102 60Z"/>
  <path fill="#07090c" d="M188 31 Q240 51 292 31 C281 81 199 81 188 31"/>
  <path fill="none" stroke="#36393f" stroke-width="5" d="M182 33 C197 88 283 88 298 33"/>
  <path fill="#07090c" opacity=".69" d="M100 197L86 132L89 72L103 152L130 259L105 215L109 339L95 443Z M380 197L394 132L391 72L377 152L350 259L375 215L371 339L385 443Z M95 443L145 373L113 438L201 440Z"/>
  <path fill="#555964" opacity=".25" d="M90 69L113 113L123 195Z M390 69L367 113L357 195Z M146 45L207 98L156 43Z M334 45L273 98L324 43Z M357 443L310 397L379 437Z"/>
  <path fill="none" stroke="#51545a" stroke-width="2" opacity=".56" d="M16 169L92 212 M464 169L388 212 M97 433Q240 454 383 433"/>
</svg>`;
