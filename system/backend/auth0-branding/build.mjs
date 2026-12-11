import { loginCSS } from './styles.mjs';
// Inline local assets: the hosted login never needs a development server.
import { readFile, writeFile } from 'node:fs/promises';
import { paintDroneBadge } from '../../../rax/pair-badge.mjs';
import { symbolSquares } from '../../../rax/symbols.mjs';
import { glyphRows } from '../../../rax/handle-font.mjs';
const sprite = [];
symbolSquares('drone', 0x72f2ec, (x, y, ink) => sprite.push([x, y, ink]));
const letters = Object.fromEntries(Object.entries(glyphRows).filter(([key]) => /^[a-zA-Z0-9?-]$/.test(key)));
const badge = `const canvas = document.getElementById('rax-pair-drone');
if (canvas) (${paintDroneBadge})(canvas, canvas.dataset.name, ${JSON.stringify(letters)}, ${JSON.stringify(sprite)});`;
const here = new URL('./', import.meta.url);
const template = new URL('template.html', here);
const css = await loginCSS();
const fit = await readFile(new URL('fit.js', here), 'utf8');
const html = (await readFile(template, 'utf8'))
  .replace(/(<script id="ac-pair-badge">)[\s\S]*?(<\/script>)/, (_, a, b) => a + '\n' + badge + '\n' + b)
  .replace(/(<style id="ac-login-style">)[\s\S]*?(<\/style>)/, (_, a, b) => `${a}\n${css}  ${b}`)
  .replace(/(<script id="ac-login-fit-script">)[\s\S]*?(<\/script>)/, (_, a, b) => `${a}\n${fit}  ${b}`);
await writeFile(template, html);
