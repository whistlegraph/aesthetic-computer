// Same card and pixel mark as raX pairing. No scripts, login or card fields.
// Keep the signed URL and artwork out of asset requests.
import { readFileSync } from 'node:fs';
import { cardFile } from './auth0-branding/styles.mjs';
import { raxMarkSVG } from '../../rax/rax-mark.mjs';
import { gibT, product, printable, orderable, oneSize } from '../../rax/gib-t-product.mjs';

const mark = raxMarkSVG({ suffix:'.ac', label:'raX.ac', em:true });
const card = readFileSync(cardFile,'utf8');
const options = Object.keys(gibT.variants).map(size =>
  `<label><input type="radio" name="size" value="${size}" required><span>${size}</span></label>`
).join('');

export function phonePage(record, error = '') {
  const item=product(record?.color ?? 'black');
  if(!record || !item) return shopPage('<h1>Link expired</h1><p>Select Get QR in the Gib Room for a new code.</p>');
  const title=item.color && !item.tee?'Gib T':item.name;
  const detail=item.color?`<i style="background:${item.hex}"></i>${item.shade || item.name} · Bella + Canvas 3001`:item.size+' · '+item.detail;
  const preview=record.preview ?
    `<img width="480" height="480" alt="${item.tee?item.name:'Your gib pic on the '+item.name+(item.color?' Gib T':'')}" src="data:image/png;base64,${Buffer.from(record.preview).toString('base64')}">` : '';
  const summary=`${preview}
    <h1>${title} <strong>$${item.cents/100}</strong></h1>
    <p>${detail}</p>`;
  if (!orderable(item)) return shopPage(summary+'<p>This item is no longer for sale.</p>');
  if (!printable(item,record)) return shopPage(summary+'<p>Preview only. Open the item again in the Gib Room to order.</p>');
  return shopPage(`${summary}
    <form method="post">
      ${item.color?`<fieldset><legend>Unisex size</legend><div>${options}</div></fieldset>`:`<input type="hidden" name="size" value="${oneSize}">`}
      ${error ? '<p role="alert">'+error+'</p>' : ''}
      <button type="submit">Continue to Stripe</button>
      <small>US shipping included · Tax extra<br>Printed by Printful</small>
    </form>`);
}

export function shopPage(content) {
  return `<!doctype html><html lang="en"><head><meta charset="utf-8">
  <meta name="viewport" content="width=device-width,initial-scale=1">
  <meta name="referrer" content="no-referrer"><title>Gib Room · raX.ac</title>
  <style>
    ${card}
    *{box-sizing:border-box}
    :root{color-scheme:light dark;--widget-background-color:#fdeef5;--input-background-color:#fffafc;--muted:#675261}
    body{margin:0;display:flex;min-height:100svh;padding:16px 12px max(20px,env(safe-area-inset-bottom));
      background:#50465a var(--page-background-image) center/cover no-repeat fixed;
      color:var(--font-default-color);font:17px/1.35 system-ui,sans-serif}
    main{margin:auto;width:min(100%,440px);overflow:hidden;padding:0 20px 16px;background:var(--widget-background-color);
      border:var(--box-border-width) solid var(--box-border-color);border-radius:var(--border-radius-outer);box-shadow:var(--shadow-component-outer)}
    header{display:grid;place-items:center;margin:0 -20px;padding:14px;font-size:48px;box-shadow:inset 0 -2px #48214522}
    img{display:block;width:100%;height:clamp(145px,calc(100svh - 530px),338px);object-fit:contain;margin:8px auto 0}
    h1{display:flex;align-items:center;justify-content:space-between;font-size:1.55rem;margin:10px 0 2px;letter-spacing:-.035em}
    strong{font:700 1.6rem var(--ac-code-font);color:var(--link-color)}
    p,small{color:var(--muted);font-size:.92rem}p{margin:0 0 14px}small{display:block;text-align:center;margin-top:12px;font-size:.85rem}
    fieldset,legend{padding:0;margin:0;border:0}fieldset{min-inline-size:0}legend{font-weight:600}
    div{display:grid;grid-template-columns:repeat(3,1fr);gap:7px;margin:8px 0 16px}
    label{position:relative}input{position:absolute;inset:0;width:100%;height:100%;margin:0;opacity:0;cursor:pointer}
    label span,button,a{display:grid;place-items:center;min-height:44px;border:1px solid var(--input-border-color);border-radius:var(--input-border-radius);background:var(--input-background-color);font-weight:600}
    input:checked+span{background:var(--ac-action-ink);border-color:var(--ac-action);color:white;box-shadow:inset 0 0 0 2px var(--ac-action)}
    input:focus-visible+span,button:focus-visible,a:focus-visible{outline:3px solid var(--base-focus-color);outline-offset:2px}
    button,a{width:100%;font:inherit;font-weight:650;min-height:54px;background:var(--ac-action);color:var(--ac-action-ink);border-color:var(--ac-action-edge);border-radius:var(--button-border-radius);cursor:pointer;text-decoration:none}
    button:hover,a:hover{background:var(--ac-action-hover)}
    label,button{-webkit-tap-highlight-color:transparent}
    i{display:inline-block;vertical-align:-.12em;width:1em;height:1em;border:1px solid currentColor;border-radius:50%;margin-right:.42em}
    [role=alert]{color:var(--link-color);font-weight:600}
    @media(prefers-color-scheme:dark){
      :root{--widget-background-color:#1d1522;--input-background-color:#120d16;--input-border-color:#8f7a99;--font-default-color:#f6eaf2;--muted:#cfbfd5;--link-color:#ff8ac6;--base-focus-color:#ff8ac6}
      body{background-image:linear-gradient(#100c224d,#100c224d),var(--page-background-image)}
      .rax-band{animation:none;background-color:#312344;--raxmark-r:#ff5ff0;--raxmark-a:#ffe600;--raxmark-a-b1:#50efc1;--raxmark-a-b3:#ff8ac6;--raxmark-x:#ff5959;--raxmark-y:#46ff46;--raxmark-z:#80aaff;--raxmark-dot:#ff8ac6;--raxmark-shadow:#090d17}
    }
    @media(max-height:700px){body{padding-block:8px 14px}header{font-size:36px;padding:10px}h1{margin-top:4px}small{margin-top:6px}}
  </style></head><body><main class="ac-card"><header class="rax-band">${mark}</header>${content}</main></body></html>`;
}
