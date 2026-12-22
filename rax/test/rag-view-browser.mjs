// Compare the first-person projector with the head drawn for a second
// camera at the very same simulation time.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { launchChrome } from './render-fixture.mjs';
import { createRaxServer } from '../server.mjs';

const fixture = `
import { createView } from './view.mjs';
import { boxesOf } from './paint.mjs';
import { turnedPoint } from './gait.mjs';
import { spawn, STAGE, STAGE_HALF } from './world.mjs';
const view = await createView(document.querySelector('#game'));
let clock = 1000;
performance.now = () => clock;
const xyz = p => [p.x,p.y,p.z];
window.sample = async ({life,time,pose}) => {
  const p = {...spawn(0),x:1,y:6,z:-4,yaw:37,pitch:0,onGround:false,alive:true,
    wrist:true,rag:true,ragAmount:1,life,...pose};
  clock = 1000*(life+time);
  function render(outside,look) {
    const filmSample = {room:[],actors:[]}, me = {...p,...look};
    view.render({seat:0,me,players:[me],roomKey:STAGE,half:STAGE_HALF,roof:true,
      stageScheme:'practice',bare:true,shadows:false,worldTime:time,filmSample,
      third:outside,wheelDevice:outside?1:0,
      camera:outside?{x:0,y:6,z:-8,yaw:0,pitch:-12}:null});
    const head = filmSample.actors.find(([mesh]) => {
      const hull = boxesOf(mesh)?.[0];
      return hull?.y===1.59 && hull.w===.42 && hull.d===.36;
    });
    return {head:head?.slice(1),eye:xyz(view.aimOrigin()),forward:xyz(view.aimForward()),up:view.cameraUp()};
  }
  const normal = render(false), look = render(false,{yaw:172,pitch:-64,lookYaw:185,lookPitch:-75});
  const {head} = render(true);
  if (!head) throw Error('Missing external head');
  const [x,y,z,yaw,pitch,,roll] = head;
  const local = v => turnedPoint(v,yaw,pitch,roll);
  const eye = local([0,1.625,.19]).map((v,k) => v+[x,y,z][k]);
  await new Promise(requestAnimationFrame);
  return {normal,look,expected:{eye,forward:local([0,0,1]),up:local([0,1,0])}};
};`;

const app = createRaxServer({guests:false,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await launchChrome();
  const page = await browser.newPage({viewport:{width:640,height:400}});
  const errors = [];
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:fixture}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?gl=1&grain=0&lens=0&pixel=3&fovea=0');
  await page.waitForFunction(()=>window.sample);
  const poses = [{}, {limp:true,layoutT:1,proneT:1,y:.43,onGround:true},
    {footTrick:'sideflip',footFrames:11,flipTicks:30,flipHeading:.7}];
  for (const [life,pose] of poses.entries()) {
    for (let n=0; n<=10; n++) {
      const {normal,look,expected} = await page.evaluate(opts=>window.sample(opts),{life,time:n/10,pose});
      for (const camera of [normal,look]) {
        assert.ok(!camera.head,'the first-person view hides its own head');
        for (const [axis,v] of Object.entries(expected))
          assert.ok(Math.hypot(...v.map((x,i)=>x-camera[axis][i])) < 1e-5,axis+' separated from head at '+life+'/'+n);
      }
    }
  }
  assert.deepEqual(errors,[]);
  console.log('Ragdoll eyes match the visible head in air, lying flat and during a flip.');
} finally {
  await browser?.close();
  await app.close();
}
