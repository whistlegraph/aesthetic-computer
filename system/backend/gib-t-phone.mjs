// The phone needs no account, scripts, webfonts, analytics or card fields.
// All artwork comes from the validated PNG in the same private response.
import { gibT, shirts } from '../../rax/gib-t-product.mjs';

export function phonePage(record, error = '') {
  const tee=shirts[record?.color ?? 'black'];
  const price = '$'+gibT.cents/100;
  const options = Object.keys(gibT.variants).map(size =>
    `<label><input type="radio" name="size" value="${size}" required><span>${size}</span></label>`
  ).join('');
  const preview=record?.preview ?
    `<img width="480" height="480" alt="Your death frame on a ${tee.name} Gib T" src="data:image/png;base64,${Buffer.from(record.preview).toString('base64')}">` : '';
  const content = !record
    ? '<h1>Link expired</h1><p>Choose Show QR in the Gib Room for a new code.</p>'
    : `${preview}
      <h1>Gib T <span>${price}</span></h1>
      <p><i style="background:${tee.hex}"></i>${tee.name} · Bella + Canvas 3001</p>
      <form method="post">
        <fieldset><legend>Unisex size</legend><div>${options}</div></fieldset>
        <p>Printed by Printful. US shipping included. Tax extra.</p>
        ${error ? '<p role="alert">'+error+'</p>' : ''}
        <button type="submit">Continue to Stripe</button>
      </form>`;
  return `<!doctype html><html lang="en"><head><meta charset="utf-8">
  <meta name="viewport" content="width=device-width,initial-scale=1">
  <meta name="referrer" content="no-referrer"><title>Gib T · raX</title>
  <style>
    *{box-sizing:border-box}body{margin:0;color:#eafff7;background:#061c2c;font:16px/1.35 ui-monospace,monospace}
    main{margin:auto;max-width:27rem;padding:16px 18px max(18px,env(safe-area-inset-bottom))}
    img{display:block;width:100%;height:clamp(136px,34svh,352px);object-fit:contain;background:#8adad5;image-rendering:pixelated}
    h1{display:flex;justify-content:space-between;font-size:2rem;color:#acffea;margin:14px 0 0}
    h1 span{color:#ffe78f}p{margin:4px 0 14px;color:#c7e7f0;font-size:.94rem}
    fieldset,legend{padding:0;margin:0;border:0}fieldset{min-inline-size:0}legend{font-weight:bold}
    div{display:grid;grid-template-columns:repeat(3,1fr);gap:6px;margin:8px 0 12px}
    label{position:relative}input{position:absolute;inset:0;width:100%;height:100%;margin:0;opacity:0;cursor:pointer}
    label span,button{display:grid;place-items:center;min-height:44px;border:1px solid #77bcbd}
    input:checked+span{background:#caff77;color:#061c2c;font-weight:bold}
    input:focus-visible+span,button:focus-visible{outline:2px solid white;outline-offset:1px}
    button{width:100%;font:inherit;font-weight:bold;min-height:52px;background:#ffe78f;color:#061c2c;cursor:pointer;border:0}
    i{display:inline-block;vertical-align:-.1em;width:1em;height:1em;border:1px solid currentColor;margin-right:.45em}
    [role=alert]{color:#ffc2b1}
  </style></head><body><main>${content}</main></body></html>`;
}
