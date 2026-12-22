import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn, CFG, actionRay, along, muzzleAt, playerTurn, direction } from '../world.mjs';
import { bowlHeight, SPRAY_REACH } from '../skate-bowl.mjs';
import { flipEye, headUp } from '../trick-hud.mjs';
import { gripPoint, carryPose, heldPose } from '../sights.mjs';
import { wristCorners, turnedWrist } from '../wrist.mjs';
import { bitePoint, bodyBounds, bodyRay, moving, lines, shotContact } from '../hitboxes.mjs';
import { Match, hitZone } from '../match.mjs';
import { nadeLaunch } from '../nade-throw.mjs';
import { Rounds, ROUND_SPEED } from '../rounds.mjs';
import { LocalPresentation } from '../presentation.mjs';
import { interpolate } from '../net.mjs';
import { drawTorch } from '../torch.mjs';
import { Projector } from '../project.mjs';

const upright = {...spawn(0), x:1,y:5,z:2, yaw:0,pitch:0, onGround:false};
const flip = {...upright, footTrick:'frontflip',footFrames:15,flipTicks:30,footStartSeq:1};
const twist = {...flip, yaw:23,pitch:-38,flipHeading:.93,flipOpen:{at:7,t0:.29,twist:1},footFrames:16,layoutT:.3};
const xyz = ({x,y,z}) => [x,y,z];
const velocity = ({vx,vy,vz}) => [vx,vy,vz];
function close(a,b) {
  assert.ok(Math.hypot(...a.map((n,k)=>n-b[k])) < 1e-7, a+' vs '+b);
}

test('at half a front flip the eyes and sightline invert around the hip', () => {
  const {origin,dir} = actionRay(flip);
  close(xyz(origin),[1,3.4,2]);
  close(xyz(dir),[0,0,-1]);
  close(xyz(muzzleAt(flip)),[.7,3.95,1.55]);
  assert.equal(hitZone(flip,bitePoint(flip)),'head');
  assert.match(hitZone(flip,{x:1,y:5,z:2}),/^leg-/);
  for (const footFrames of [0,30]) assert.equal(playerTurn({...flip,footFrames}),null);
});

test('camera, weapon sockets, wrist face and arm targets agree through the whole turn', () => {
  const prop = {x:2,y:4.5,z:2.1,yaw:.74,pitch:-.8,roll:.4,scale:.8,on:[1,2,3],n:[0,1,0]};
  const tip = [.12,.08,.4], lock = {x:5,y:2,z:-7};
  for (const pose of [flip,{...flip,footTrick:'backflip'},{...flip,footTrick:'sideflip',flipSide:-1},twist]) {
    for (let footFrames=1; footFrames<30; footFrames+=.5) {
      const p = {...pose,footFrames}, turn = playerTurn(p);
      const aim = actionRay(p);
      const eye = flipEye(p,p,p.y-CFG.eyeHeight+.9,{
        forward:xyz(direction(p.yaw,p.pitch)),right:xyz(direction(p.yaw-90)),up:xyz(direction(p.yaw,p.pitch+90))
      });
      close(xyz(aim.origin),xyz(eye.eye));
      close(xyz(aim.dir),eye.forward);
      close([turn.vector(0,1,0)[1]],[headUp(p)]);
      const carried = heldPose(turn,prop);
      close(gripPoint(carried,tip), turn.point(...gripPoint(prop,tip)));
      close(gripPoint(turn.inverse().pose(carried),tip),gripPoint(prop,tip));
      const aimed = heldPose(turn,prop,lock);
      const length = Math.hypot(lock.x-aimed.x,lock.y-aimed.y,lock.z-aimed.z);
      close(gripPoint(aimed,[0,0,length]),xyz(lock));
      const corners = wristCorners(turnedWrist(prop,turn));
      wristCorners(prop).forEach((c,i)=>close(corners[i],turn.point(...c)));
    }
  }
});

test('torch lights and sparks move with the flame and grip', () => {
  const turn = playerTurn(twist);
  function lights(rotation) {
    const positions = [], capture = point => positions.push(point);
    drawTorch(()=>{}, {point:capture,glint:capture,blob:capture},1,4.4,2.3,1,1,rotation);
    return positions;
  }
  const turned = lights(turn);
  assert.ok(turned.length > 2);
  lights(null).forEach((point,i)=>close(turned[i],turn.point(...point)));
});

test('a grab starts on the rack and a release starts at the last grip, including roll', () => {
  const rack = {x:1,y:4,z:1,yaw:0,pitch:0};
  const hand = playerTurn(twist).pose(rack), socket = [.2,.4,.15];
  const loose = carryPose(null,rack,-1,0);
  const grab = carryPose(loose,hand,0,10);
  close(gripPoint(grab.pose,socket),gripPoint(rack,socket));
  const held = carryPose(grab,hand,0,250);
  const drop = carryPose(held,rack,-1,260);
  close(gripPoint(drop.pose,socket),gripPoint(hand,socket));
  close(gripPoint(carryPose(drop,rack,-1,500).pose,socket),gripPoint(rack,socket));
});

test('the room and prediction fire and throw from the rotated hand in the camera direction', () => {
  const m = new Match(), s = m.seats[m.join()], muzzle = {y:.1,z:.35};
  const p = Object.assign(s.player,twist), turn = playerTurn(p), {dir} = actionRay(p);
  const rest = {...p,footTrick:null,layoutT:0};
  close(xyz(m.hand(p)),turn.point(...xyz(m.hand(rest))));
  const grenade = {id:'nade',cool:{},holder:p.seat};
  m.release(grenade,p,17,3.5);
  close(xyz(grenade),xyz(m.hand(p)));
  close(velocity(grenade),velocity(nadeLaunch(p,1)));
  for (const sight of [null,{x:2,y:6,z:-5}]) {
    const rounds = new Rounds();
    rounds.fire(p,1,muzzle,300,[],null,sight);
    m.fireGun(p,{id:'gun',muzzle,ammo:2},{sight});
    const shot = m.bullets.at(-1);
    close(xyz(shot),xyz(rounds.mine[0]));
    close(velocity(shot),velocity(rounds.mine[0]));
    if (!sight) {
      close(xyz(shot),turn.point(...xyz(muzzleAt(rest,muzzle))));
      close(velocity(shot),xyz(dir).map(v=>v*ROUND_SPEED));
    }
  }
});

test('an aimed grab chooses the object in the inverted view and finishes there', () => {
  const m = new Match(), s = m.seats[m.join()];
  Object.assign(s.player,flip);
  const add = (id,y,z) => m.items.set(id,{id,kind:'shoot',x:1,y:y-.16,z,vx:0,vy:0,vz:0,holder:-1,cool:{}});
  add('behind',5,3);
  add('ahead',3.4,1);
  m.reachForItem(s,true);
  assert.equal(s.grab,'ahead');
  m.tick += m.items.get('ahead').grab.ticks;
  m.stepGrabs();
  assert.equal(m.held(0).id,'ahead');
});

test('chalk reaches the floor and airborne spray starts from the inverted eye', () => {
  const m = new Match(), s = m.seats[m.join()];
  const p = Object.assign(s.player,flip);
  const stick = {id:'draw',holder:p.seat,kind:'chalk'};
  m.setStageScheme('practice');
  m.items.set(stick.id,stick);
  const mark = {x:p.x,y:bowlHeight(p.x,p.z,m.half),z:p.z};
  assert.equal(m.bowlChalk({...p,footTrick:null},mark),null);
  assert.deepEqual(m.bowlChalk(p,mark),mark);
  stick.kind = 'spraypaint';
  m.bowlPaint = {};
  const {origin} = actionRay(p);
  const target = {x:origin.x,y:origin.y+SPRAY_REACH,z:origin.z,air:true};
  close(xyz(m.bowlChalk(p,target)),xyz(target));
});

test('a sideways head is where shots, bites, target brackets and debug edges find it', () => {
  const p = {...flip,footFrames:8}, head = bitePoint(p), dir = {x:1,y:0,z:0};
  const from = along(head,dir,-2);
  close([bodyRay(from,dir,p,4)],[1.6]);
  assert.equal(bodyRay(along(upright,dir,-2),dir,p,4),Infinity);
  const contact = shotContact(from,dir,{objects:[],actors:[],players:[p],seat:1,time:0,half:30});
  close(xyz(contact),xyz(along(from,dir,1.6)));
  assert.equal(hitZone(p,contact),'head');
  const bounds = bodyBounds(p);
  const edges = lines(moving({players:[p]}).filter(s=>s.kind==='body'));
  assert.equal(edges.length,12);
  close([bounds.zMax],[Math.max(...edges.flatMap(e=>[e[2],e[5]]))]);
  assert.ok(bounds.zMax > head.z && head.z > p.z+.5);
  assert.equal(moving({players:[p],from:head}).length,0);
});

test('a round clipping a wing still finds it after the body turns', () => {
  const m = new Match(), s = m.seats[m.join()];
  const p = Object.assign(s.player,flip,{footFrames:8,wings:3}), turn = playerTurn(p);
  const from = turn.position({x:p.x+5,y:p.y-.5,z:p.z-.5});
  const contact = m.projectileContact(from,{x:-1,y:0,z:0},10,0,1);
  assert.equal(contact.wing,p);
  assert.equal(contact.body,null);
});

test('the local view and spectator use the same fractional frame and layout', () => {
  const a = {...twist,footFrames:6,layoutT:0,flipTicks:24,flipOpen:null};
  const b = {...twist,footFrames:7,flipOpen:{at:7,t0:7/24,twist:1}};
  const local = new LocalPresentation();
  local.reset(a);
  local.step(b);
  const shown = local.sample(.5,0);
  const remote = interpolate([{tick:1,players:[a]},{tick:2,players:[b]}],1.5,0);
  assert.equal(shown.footFrames,6.5);
  assert.equal(shown.layoutT,.15);
  close(xyz(actionRay(shown).origin),xyz(actionRay(remote).origin));
  close(xyz(actionRay(shown).dir),xyz(actionRay({...a,footFrames:6.5,layoutT:.15}).dir));
  local.step({...flip,footStartSeq:2,footFrames:1});
  assert.equal(local.sample(.5,0).footFrames,1);
});

test('POV replay retains roll and a full camera basis while looking vertically', () => {
  const camera = new Projector({});
  const eye = {x:0,y:0,z:0};
  for (const [aim,up,right] of [
    [{x:0,y:0,z:-1},[0,-1,0],[-1,0,0]],
    [{x:0,y:1,z:0},[0,0,1],[1,0,0]],
  ]) {
    camera.replayCamera({eye,aim,up},1,1,false);
    close(camera.up,up);
    close(camera.right,right);
  }
});
