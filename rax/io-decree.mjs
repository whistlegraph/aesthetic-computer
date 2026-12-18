import { raxMarkSVG } from './rax-mark.mjs';
import { guideHead } from './meta/guide.mjs';
import { touchArt } from './touch-art.mjs';
import { playButtons, touchButtons, stickHome } from './touch.mjs';

const escape = s => s.replaceAll('&','&amp;').replaceAll('<','&lt;').replaceAll('>','&gt;');
const modes = [
  ['aim', 'On foot', {body:true}, 'RB · focus', 'L3 · dash', 'A / R3 · jump'],
  ['display', 'In a display', {docked:true}, 'RB · leave', 'L3 · 2×', 'A / R3 · press'],
  ['board', 'Skateboard', {body:true, skate:true}, 'Y · step off', 'L3 · jump off', 'A / R3 · ollie'],
];

function controller([id, , , right, left, bottom]) {
  const b = id === 'board' ? 'hold duck' : id === 'aim' ? 'toggle duck' : 'leave';
  return `<svg viewBox="0 0 520 322" aria-hidden="true">
    <path d="M122 80 Q124 53 169 53 H351 Q396 53 398 80" stroke="#84819a" fill="none" stroke-width="12"/>
    <path d="M119 82 Q142 52 194 75 Q260 89 326 75 Q378 52 401 82
      Q433 117 452 246 Q454 301 409 275 L344 221 H176 L111 275 Q66 301 68 246 Q87 117 119 82Z" fill="#34344b" stroke="#777991" stroke-width="3"/>
    <g stroke="#121323" fill="#676b86" stroke-width="7">
      <circle cx="150" cy="128" r="31" fill="#9de6ff"/><circle cx="312" cy="183" r="29"/>
      <path d="M193 154h21v19h19v21h-19v19h-21v-19h-19v-21h19Z"/>
    </g>
    <circle cx="260" cy="115" r="14" fill="#dfd7f7"/>
    <g font-size="17" fill="#151622" text-anchor="middle">
      ${[[368,162,'#b0e9ab','A'],[399,131,'#ff9078','B'],[337,131,'#8be2ff','X'],[368,100,'#ffe066','Y']].map(([x,y,c,k]) =>
        `<circle cx="${x}" cy="${y}" r="17" fill="${c}"/><text x="${x}" y="${y+6}">${k}</text>`).join('')}
    </g>
    <g fill="none" stroke-width="3">
      <path d="M150 128H39V49" stroke="#9de6ff"/>
      <path d="M${id === 'board' ? '368 100' : '354 54'}V42H477" stroke="#ffe066"/>
      <path d="M416 131H476V282" stroke="#ff9078"/>
      <path d="M312 183V242L262 285M368 173V242L262 285" stroke="#b0e9ab"/>
    </g>
    <g font-size="23" font-weight="bold">
      <text x="18" y="33" fill="#9de6ff">${left}</text>
      <text text-anchor="end" x="500" y="28" fill="#ffe066">${right}</text>
      <text x="514" y="309" text-anchor="end" fill="#ff9078" font-size="20">B · ${b}</text>
      <text x="289" y="309" text-anchor="end" fill="#b0e9ab">${bottom}</text>
    </g></svg>`;
}

// A path per ink. Reuse each drawing on the glass and in its larger key.
const artId = name => 'touch-' + name.replaceAll(' ', '-');
function symbol(name, runs) {
  const paths = new Map();
  for (const {x,y,w,color} of runs) paths.set(color, (paths.get(color) || '') + `M${x} ${y}h${w}v1h-${w}Z`);
  return `<symbol id="${artId(name)}" viewBox="0 0 20 14">${[...paths].map(([c,d]) =>
    `<path fill="#${c.toString(16)}" d="${d}"/>`).join('')}</symbol>`;
}

function cap({name,color,w,h,x,y}) {
  const u = Math.floor(Math.min(w/22, h/16));
  return `<g transform="translate(${x} ${y})" shape-rendering="crispEdges">
    <path fill="#${color.toString(16)}" d="M${u} 0H${w-u}v${u}h${u}V${h-u}h-${u}v${u}H${u}v-${u}H0V${u}h${u}Z"/>
    <rect x="${2*u}" width="${w-4*u}" height="${u}" fill="white"/>
    <use href="#${artId(name)}" x="${w/2-10*u}" y="${h/2-7*u}" width="${20*u}" height="${14*u}"/>
  </g>`;
}

// Use the same button placement, colours and labels as the game.
function glass([, , state], tablet) {
  const [w,h,inset] = tablet ? [1024,768,20] : [390,740,34];
  const caps = touchButtons('play', w, h, {context:playButtons(state), inset, device:tablet ? 'ipad' : 'iphone'});
  const { x,y,r } = stickHome(w,h,0,inset);
  const side = tablet ? 12 : 155;
  const arrows = state.docked ? `<text x="${w/2}" y="${h*.4}" text-anchor="middle">tap or drag</text>` : `
    <g transform="translate(${x} ${y})">
      <circle r="${r}" stroke="#9de6ff" fill="none" stroke-width="6"/>
      <rect x="-17" y="-17" width="34" height="34" rx="3" fill="#9de6ff"/>
      <text x="${tablet ? r + 36 : -r - 78}" y="12" text-anchor="${tablet ? 'start' : 'end'}">${state.skate?'steer':'move'}</text>
      ${tablet ? '' : '<path d="M-60 0H-115" stroke="#9de6ff" stroke-width="4"/>'}
    </g>
    <g transform="translate(${w*.69} ${h*.42})" text-anchor="middle">
      <path d="M-63 0H63m-20 -20 20 20-20 20M-43 -20-63 0-43 20M0 -63V63m-20 -20 20 20 20-20M-20 -43 0-63 20-43" fill="none" stroke="#9de6ff" stroke-width="7"/>
      <text y="111">look</text>
    </g>`;
  return `<svg viewBox="${-side} -12 ${w+2*side} ${h+24}" aria-hidden="true">
    <rect width="${w}" height="${h}" rx="48" stroke="#84819a" stroke-width="10" fill="#202335"/>
    <g fill="#fff2dc" font-size="40">${arrows}</g>
    ${caps.filter(b=>b.name==='duck').map(b=>`<text text-anchor="middle" fill="#b0e9ab" font-size="28"
      x="${b.x+b.w/2}" y="${b.y-9}">hold</text>`).join('')}
    ${caps.map(cap).join('')}
    <rect x="${w*.38}" y="${h-15}" rx="4" width="${w*.24}" height="7" fill="#c4c6de"/>
  </svg>
  <div class="key">${caps.reverse().map(b => `<span><svg aria-hidden="true" viewBox="0 0 ${b.w} ${b.h}">${cap({...b,x:0,y:0})}</svg>${b.name}</span>`).join('')}</div>`;
}

const css = `
*{box-sizing:border-box}
body{max-width:112em;margin:auto;padding:2vw 3vw 5vw;background:#11121e;color:#f9f3de;font:clamp(16px,1vw,23px)/1.38 system-ui,sans-serif}
header,nav,.choices{display:flex;align-items:center;flex-wrap:wrap;gap:1em}
header{justify-content:space-between}h1{font-size:clamp(36px,3vw,72px);letter-spacing:-.04em;color:#fff5dd}
a,summary{color:#9de6ff;text-underline-offset:.18em}summary{cursor:pointer;margin:1em 0}
input{position:absolute;opacity:0;width:1px;height:1px;pointer-events:none}
.choices{gap:.4em;margin:1.3em 0 1em}
label{padding:.45em .8em;cursor:pointer;background:#292a40;color:#cccde6;border-radius:4px}
label:hover{background:#424160}
${modes.map(([id])=>`#${id}:checked~.choices [for="${id}"]{background:#ffe066;color:#191623}
#${id}:focus-visible~.choices [for="${id}"]{outline:3px solid white;outline-offset:3px}
#${id}:checked~.layouts .${id}{display:grid}`).join('\n')}
figure{margin:0;min-width:0}figcaption{font-weight:700;font-size:1.15em}
.layouts{display:grid;grid-template-columns:1fr 1.12fr 1fr;gap:3vw;margin-bottom:1.4em}
.device{display:none;height:clamp(334px,25vw,510px);place-items:center}
.device>svg{width:100%;height:100%;min-height:0;background:transparent;font-family:ui-monospace,monospace;font-weight:bold}
.key{display:flex;justify-content:center;gap:min(1.1em, 1.6vw);text-align:center}
.key span{min-width:4.2em;white-space:nowrap}
.key svg{display:block;width:4em;margin:0 auto .3em}
.device:has(.key){grid-template-rows:1fr auto;gap:.6em}
.scroll{overflow-x:auto}table{width:100%;min-width:50em;border-collapse:collapse;font-size:1em}
th,td{padding:.52em .6em;border-bottom:1px solid #36374d;text-align:left}
thead th{color:#9de6ff;background:#24263a}tbody th{color:#fff4d8}td{color:#dedcf1}
td:first-of-type{color:#ffe066}tr:hover{background:#24263a}
pre{white-space:pre-wrap;overflow-wrap:anywhere;line-height:1.55}
@media(max-width:820px){.layouts{grid-template-columns:1fr}.phone{order:-1}.phone .device{height:min(119vw,465px)}.device{height:min(67vw,340px)}.choices{font-size: .86em}label{padding:.5em}body{padding:1em}}
`;

export function renderDecree(source) {
  const rows = source.split('### Player controls and platform layouts\n')[1].trimStart().split('\n\n')[0]
    .split('\n').map(row => row.split('|').slice(1,-1).map(s => escape(s.trim())));
  const [head, , ...body] = rows;
  const figures = ['Xbox','Phone','Tablet'].map((name,i) =>
    `<figure class="${name.toLowerCase()}"><figcaption>${name}</figcaption>${modes.map(mode =>
      `<div class="device ${mode[0]}">${i ? glass(mode,i===2) : controller(mode)}</div>`).join('')}</figure>`);
  const headTags = guideHead('io', 'Rax controls · Keyboard, controller and touch',
    'See the Rax controls for keyboard and mouse, Xbox controller, phones and tablets. Switch layouts for walking, skateboarding and using displays.');
  return `${headTags}<style>${css}</style>
  <body><svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>${[...touchArt].map(([name,runs])=>symbol(name,runs)).join('')}</defs></svg>
  <header><h1 aria-label="Rax controls">${raxMarkSVG({em:true})} Controls</h1><nav><a href="./">Play Rax</a><a href="./about">How to play</a><a href="./manual">Manual</a><a href="#full">Rax IO Decree</a></nav></header>
  <main>${modes.map(([id],i)=>`<input type="radio" name="scene" id="${id}" ${i?'':'checked'}>`).join('')}
  <div class="choices">${modes.map(([id,name])=>`<label for="${id}">${name}</label>`).join('')}</div>
  <div class="layouts">${figures.join('')}</div>
  <div class="scroll" tabindex="0"><table aria-label="Player controls"><thead><tr>${head.map(h=>`<th scope="col">${h}</th>`).join('')}</tr></thead>
  <tbody>${body.map(([name,...cells])=>`<tr><th scope="row">${name}</th>${cells.map(c=>`<td>${c}</td>`).join('')}</tr>`).join('')}</tbody></table></div>
  <details><summary>Full decree · INPUT.md</summary><pre id="full">${escape(source.slice(source.indexOf('# The Rax')))}</pre></details>
  </main></body></html>`;
}
