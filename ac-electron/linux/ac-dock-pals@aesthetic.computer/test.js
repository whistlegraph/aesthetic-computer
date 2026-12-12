// gjs -m test.js OUT_DIR — renders a few frames to PNG without the shell.
import Cairo from 'cairo';
import System from 'system';
import { drawIcon, identity, loadSheet, look } from './draw.js';

const out = System.programArgs[0] ?? '/tmp';
const here = System.programPath.replace(/\/[^/]*$/, '');
const sheet = loadSheet(['/opt/aesthetic-computer/resources/pals-spin/sheet-3x.png', `${here}/sheet-3x.png`]);
if (!sheet) throw new Error('no pals sheet');

for (const dark of [true, false]) {
  for (const frame of [0, 15, 30, 45]) {
    const size = 256;
    const surface = new Cairo.ImageSurface(Cairo.Format.ARGB32, size, size);
    const cr = new Cairo.Context(surface);
    drawIcon(cr, size, look(dark, 'blue'), sheet, frame);
    cr.$dispose();
    surface.writeToPNG(`${out}/pals-${dark ? 'dark' : 'light'}-${frame}.png`);
  }
}
// Named windows: each its own ink and label, the same every time, at a dock's sizes.
if (identity('(...) · Aesthetic Computer') !== null || identity('') !== null) throw new Error('an unnamed window has no identity');
if (identity('rax · Random Access XYZ').label !== 'rax' || identity('@jeffrey/hub').label !== 'jeffre') throw new Error('label');
if (String(identity('rax · a').ink) !== String(identity('rax · b').ink)) throw new Error('one name, one ink');
for (const title of ['rax · Random Access XYZ', 'prompt · Aesthetic Computer', 'profile-rest · Aesthetic Computer', 'notepat · Aesthetic Computer']) {
  for (const size of [256, 48]) {
    const surface = new Cairo.ImageSurface(Cairo.Format.ARGB32, size, size);
    const cr = new Cairo.Context(surface);
    const who = identity(title);
    drawIcon(cr, size, look(true, 'blue'), sheet, 0, who);
    cr.$dispose();
    surface.writeToPNG(`${out}/who-${who.name}-${size}.png`);
  }
}
print('ok');
