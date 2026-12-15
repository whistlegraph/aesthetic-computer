import { characterColors } from '../../public/auth0/handle.mjs';
import { loginCSS } from './styles.mjs';
// Inline local assets: the hosted login never needs a development server.
import { readFile, writeFile } from 'node:fs/promises';
import { raxMarkSVG } from '../../../rax/rax-mark.mjs';
const mark = raxMarkSVG({ suffix: '.ac', label: 'raX.ac', em: true });
const here = new URL('./', import.meta.url);
const template = new URL('template.html', here);
const css = await loginCSS();
const fit = await readFile(new URL('fit.js', here), 'utf8');
const html = (await readFile(template, 'utf8'))
  .replace(/(<div id="rax-pair-mark">)[\s\S]*?(<\/div>)/, (_, a, b) => a + mark + b)
  .replace(/(\/\* ac-colors:start \*\/)[\s\S]*?(\/\* ac-colors:end \*\/)/, (_, a, b) => a + '\n' + characterColors.toString() + '\n      ' + b)
  .replace(/(<style id="ac-login-style">)[\s\S]*?(<\/style>)/, (_, a, b) => `${a}\n${css}  ${b}`)
  .replace(/(<script id="ac-login-fit-script">)[\s\S]*?(<\/script>)/, (_, a, b) => `${a}\n${fit}  ${b}`);
await writeFile(template, html);
