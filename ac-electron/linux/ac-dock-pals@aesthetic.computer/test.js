// gjs -m test.js OUT_DIR — renders a few frames to PNG without the shell.
import Cairo from 'cairo';
import System from 'system';
import { drawIcon, loadSheet, look } from './draw.js';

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
print('ok');
