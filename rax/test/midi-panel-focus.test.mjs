import test from 'node:test';
import assert from 'node:assert/strict';
import { createPanels, bowlFocusPanels, panelAxes, BOWL_SCREEN_REACH, PANEL_REACH } from '../panel.mjs';
import { VOICE_PANEL } from '../bell-grip.mjs';
import { midiPadPiece } from '../pieces/midi-pad.mjs';
import { dockPose } from '../dock.mjs';

test('the MIDI pad uses bank screen focus beyond tapping distance', () => {
  const panels = createPanels();
  const voice = panels.mount({ id:'voice-panel', label:'piano voice', piece:midiPadPiece(), ...VOICE_PANEL });
  const pool = { id:'pool-panel', hidden:true };
  const bank = [pool];
  const screens = bowlFocusPanels(bank, voice);
  assert.ok(screens.includes(voice));
  assert.ok(screens.includes(pool));
  assert.deepEqual(bank, [pool], 'visibility and sharing remain independent');

  const { through:[x,y,z] } = panelAxes(voice);
  const dir = {x,y,z};
  const from = d => ({x:voice.x-x*d, y:voice.y-y*d, z:voice.z-z*d});
  const origin = from((PANEL_REACH + BOWL_SCREEN_REACH) / 2);
  assert.equal(screens.aimed(origin, dir, 60), true);
  assert.equal(panels.aim(origin, dir), null, 'too far to tap directly');
  const hit = panels.aim(origin, dir, 60);
  assert.equal(hit.panel, voice);
  assert.equal(screens.inReach(hit, 0), true);

  const eye = dockPose(hit.panel, {sx:1, sy:1});
  assert.ok(eye);
  const center = panels.aim(eye, dir);
  assert.equal(center.panel, voice);
  assert.ok(Math.abs(center.x - voice.cols/2) < 1e-6);
  assert.ok(Math.abs(center.y - voice.rows/2) < 1e-6);

  const far = panels.aim(from(BOWL_SCREEN_REACH + 1), dir, 60);
  assert.equal(screens.inReach(far, 0), false);
  assert.equal(screens.inReach(far, -1), true, 'spectators can focus from afar');
  assert.equal(screens.inReach({panel:pool, t:far.t}, 0), false);
  assert.equal(screens.inReach({panel:{}, t:far.t}, 0), true, 'other panels keep their existing reach');
  voice.hidden = true;
  assert.equal(screens.aimed(origin, dir, 60), false);
  assert.equal(panels.aim(origin, dir, 60), null);
});
