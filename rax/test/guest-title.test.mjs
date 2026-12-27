import test from 'node:test';
import assert from 'node:assert/strict';
import { createPack, joinCode } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';
import { GooPass, LIMIT } from '../goo.mjs';
import { drawTitlePad, titlePadArt } from '../title-pad.mjs';
import { titleLayout, makeGuestTitle, guestPlayHint, padLayout, steamCard, steamControl } from '../guest-title.mjs';
import { liveChannels, guestLiveSign } from '../live-channels.mjs';

const pair = { url: 'https://rax.ac/pair#preview', address: '9411' };
const cells = joinCode(pair.url, ErrorCorrectLevel.L);
const hud = {safeX: 6, safeY: 6};

test('the public sign lists confirmed destinations once and ignores all other fields', () => {
  for (const names of [undefined, [], ['unknown'], {youtube:21}, 'tiktok'])
    assert.equal(liveChannels(names),null);
  const full = liveChannels(['youtube','twitch','instagram','tiktok','youtube','unknown']);
  assert.equal(full.label,'@whistlegraph is live on TikTok, Twitch, YouTube, Instagram.');
  assert.equal(full,liveChannels(['tiktok','twitch','youtube','instagram']));
  for (const art of [full.stack, full.row, full.compact]) {
    const words=[];
    art.draw((x,y,w,h)=>assert.ok(x>=0 && y>=0 && x+w<=art.w && y+h<=art.h),word=>words.push(word));
    assert.deepEqual(words.slice(0,2),['LIVE','@whistlegraph']);
    assert.deepEqual(words.slice(2),art===full.compact ? [] : ['TikTok','Twitch','YouTube','Instagram']);
  }
  assert.equal(liveChannels(['instagram']).label,'@whistlegraph is live on Instagram.');
  assert.equal(liveChannels(['twitch']).label,'@whistlegraph is live on Twitch.');
});

test('the join card combines the eye and the station without repeating a platform or hiding a zero',()=>{
  const live=liveChannels(['tiktok','twitch'],{tiktok:8,youtube:0,instagram:1});
  const words=[];
  live.compact.draw(()=>{},word=>words.push(word));
  assert.deepEqual(words,['LIVE','@whistlegraph','8','LIVE','0','1']);
  assert.ok(live.compact.w<=160);
  assert.match(live.label,/Instagram 1 viewer/);
  const changed=liveChannels(null,{instagram:0});
  assert.equal(changed.label,'@whistlegraph is live on Instagram 0 viewers.');
  assert.equal(liveChannels([],null),null);
});

test('the live sign keeps the QR, handle, controller and Start fixed in every TV pane', () => {
  const live=liveChannels(['tiktok','twitch','youtube','instagram']);
  for (const [w,h] of [[640,360],[320,360],[320,180],[240,270],[180,320]]) for (const corner of [true,false]) {
    const safe=4+Math.max(4,Math.ceil(Math.min(w,h)*.025));
    const inset={unit:1,safeX:safe,safeY:safe};
    const pack=createPack(w,h,inset);
    pack.claim('status',{x:safe,y:safe,w:w-2*safe,h:12});
    pack.claim('handle',{x:safe,y:h-safe-14,w:64,h:14});
    const steam=steamControl(w,h,'title',2,safe,safe);
    assert.ok(titleLayout(pack,w,h,cells,inset,pair.address,true,steam.at,corner));
    assert.ok(padLayout(pack,w,h,steam.at));
    assert.ok(guestPlayHint(pack,w,h));
    const before=structuredClone(pack.taken);
    assert.ok(guestLiveSign(pack,w,h,live));
    assert.deepEqual(pack.taken.slice(0,-1),before);
    assert.equal(pack.taken.at(-1).id,'guest-live');
    assert.deepEqual(pack.overlaps(),[]);
  }
});

test('Steam and Back keep the same corner and leave the controller above them', () => {
  for (const [W,H,scale] of [[640,360,1],[640,360,3],[320,180,2]]) {
    const title = steamControl(W,H,'title',scale,hud.safeX,hud.safeY);
    const scan = steamControl(W,H,'scan',scale,hud.safeX,hud.safeY);
    assert.deepEqual(title.at,scan.at);
    const {x,y,w,h} = title.at;
    assert.deepEqual([W-x-w,H-y-h],[hud.safeX,hud.safeY]);
    assert.ok(w<=60 && w*scale>=44 && h*scale>=44);
    let controller;
    for (const [card,control,bump] of [[pair,title,0],[steamCard,scan,6]]) {
      const inset = {safeX:hud.safeX+bump,safeY:hud.safeY+bump};
      const pack = createPack(W,H,inset);
      pack.claim('handle',{x:2,y:H-20,w:48,h:14});
      const qr = joinCode(card.url,ErrorCorrectLevel.L);
      assert.ok(titleLayout(pack,W,H,qr,inset,card.address,true,control.at));
      const pad = padLayout(pack,W,H,control.at);
      assert.equal(pad.x+pad.w,x+w);
      assert.ok(pad.y+pad.h<y);
      controller ??= pad;
      assert.deepEqual(pad,controller);
      if (card === pair) {
        assert.ok(guestPlayHint(pack,W,H));
        assert.ok(pack.taken.some(r=>r.id==='guest-start'));
      }
      assert.deepEqual(pack.overlaps(),[]);
    }
  }
});

test('a compact pairing fallback leaves no invisible Steam switch', () => {
  const pack = createPack(100,60,hud);
  const steam = steamControl(100,60,'title',2,hud.safeX,hud.safeY);
  assert.equal(titleLayout(pack,100,60,cells,hud,pair.address,false,steam.at),null);
  assert.deepEqual(pack.taken,[]);
});

test('a TV following a guest keeps the full scan margin in the upper left and the player clear', () => {
  for (const [W,H] of [[640,360],[320,180],[320,360],[180,320],[960,540]]) {
    const safe = 4 + Math.max(4,Math.ceil(Math.min(W,H)*.025));
    const inset = {safeX:safe,safeY:safe};
    const pack = createPack(W,H,inset);
    pack.claim('status',{x:safe,y:safe,w:W-2*safe,h:12});
    pack.claim('handle',{x:safe,y:H-safe-14,w:72,h:14});
    const steam = steamControl(W,H,'title',2,safe,safe);
    const {at,qr,pitch,rect,wings} = titleLayout(pack,W,H,cells,inset,pair.address,true,steam.at,true);
    assert.equal(at.x,safe);
    assert.equal(at.y,safe+14);
    assert.ok(at.x+at.w < W/3);
    assert.equal(wings,false);
    assert.ok(Number.isInteger(pitch) && pitch >= (W>=320 ? 2 : 1));
    assert.equal(qr.w,(cells.length+8)*pitch);
    assert.equal(qr.w,qr.h);
    assert.ok(rect.x<=qr.x && rect.y<=qr.y && rect.x+rect.w>=qr.x+qr.w && rect.y+rect.h>qr.y+qr.h);
    assert.ok(padLayout(pack,W,H,steam.at));
    assert.ok(guestPlayHint(pack,W,H));
    assert.deepEqual(pack.overlaps(),[]);
  }
});

test('one title reservation holds the code, address and lamps, even in a quarter of a TV', () => {
  for (const [width,height] of [[640,360],[320,360],[320,180],[240,320],[160,120],[1024,576]]) {
    const pack = createPack(width,height,hud);
    pack.claim('status',{x:width/3,y:6,w:width/2,h:12});
    const { at, rect, qr, pitch } = titleLayout(pack,width,height,cells,hud);
    assert.deepEqual(pack.overlaps(), []);
    assert.equal(pack.taken.length,2);
    assert.ok(qr.y > at.y && qr.y + qr.h < at.y + at.h);
    assert.ok(Math.abs(qr.x + qr.w/2 - width/2) <= 1);
    assert.equal(qr.w, qr.h);
    assert.equal(qr.w, (cells.length+8)*pitch);
    assert.ok(Number.isInteger(pitch) && pitch >= 1);
    assert.ok(rect.x >= at.x && rect.x+rect.w <= at.x+at.w);
    assert.ok(rect.y > at.y && rect.y+rect.h === at.y+at.h);
    assert.ok(at.x>=hud.safeX && at.y>=hud.safeY && at.x+at.w<=width-hud.safeX && at.y+at.h<=height-hud.safeY);
  }
  const slim = titleLayout(createPack(75,120,hud),75,120,cells,hud);
  assert.equal(slim.pitch,1);
  assert.ok(slim.rect.w > slim.qr.w + 2*slim.rim);
  const tight = createPack(40,40,hud);
  assert.equal(titleLayout(tight,40,40,cells,hud),null);
  assert.deepEqual(tight.taken,[]);
});

test('a narrow view keeps the QR pitch and drops the two volumes', () => {
  const layout = titleLayout(createPack(240,410,hud),240,410,cells,hud);
  assert.equal(layout.wings,false);
  assert.equal(layout.pitch,5);
  const layers = [];
  makeGuestTitle(240,410,layout,cells,pair)({overlay: mesh => layers.push(mesh)}, 0);
  assert.equal(layers.length,2);
});

test('the FF1 title fits each player’s pad and Steam link without shrinking the pairing code', () => {
  const tv = { safeX:12, safeY:12, unit:1 };
  for (const [w,h] of [[640,360],[320,360],[320,180]]) {
    const setup = () => {
      const pack = createPack(w,h,tv);
      pack.claim('status',{x:w-201,y:12,w:190,h:12});
      return pack;
    };
    const normal = titleLayout(setup(),w,h,cells,tv,pair.address);
    const pack = setup();
    const steam = steamControl(w,h,'title',2,tv.safeX,tv.safeY);
    const layout = titleLayout(pack,w,h,cells,tv,pair.address,true,steam.at);
    assert.equal(layout.pitch,normal.pitch);
    assert.ok(Math.abs(layout.qr.x+layout.qr.w/2-w/2)<=1);
    if (w < h) assert.ok(layout.scale < normal.scale);
    else assert.deepEqual(layout,normal);
    const pad = padLayout(pack,w,h,steam.at);
    assert.ok(pad && pad.y+pad.h<steam.at.y);
    assert.ok(guestPlayHint(pack,w,h));
    assert.ok(pack.taken.some(r=>r.id==='steam-link'));
    assert.deepEqual(pack.overlaps(),[]);
  }
  // When even the smallest pad cannot fit, the code still takes priority.
  const tiny = createPack(160,120,tv);
  assert.ok(titleLayout(tiny,160,120,cells,tv,pair.address,true));
  assert.equal(padLayout(tiny,160,120),undefined);
  assert.deepEqual(tiny.taken.map(r=>r.id),['guest-title']);
});

test('title motion changes the KidLisp fields and lights, leaving every QR and address vertex fixed', () => {
  const layout = titleLayout(createPack(640,360,hud),640,360,cells,hud);
  const draw = makeGuestTitle(640,360,layout,cells,pair);
  const goo = new GooPass(null, null, null, {});
  const frame = (now, still = false, full = false) => {
    goo.begin();
    if (full) goo.area = 3;
    const meshes = [];
    draw({scene:{goo}, overlay: m => meshes.push(m)}, now, still);
    assert.equal(goo.count,0, 'title fields stay out of world rendering');
    assert.equal(goo.hudCount,full ? 0 : 2);
    assert.equal(meshes.length,full ? 4 : 2);
    assert.ok(meshes.every(m=>m.length && m.every(Number.isFinite)));
    assert.ok(goo.data.every(Number.isFinite));
    return { matrix:meshes.at(-1), lights:meshes.at(-2), fields:goo.data.slice() };
  };
  const first = frame(0), next = frame(1050);
  assert.equal(next.matrix, first.matrix);
  assert.notDeepEqual(next.lights, first.lights);
  assert.notDeepEqual(next.fields, first.fields);
  assert.deepEqual(frame(5400,true),first);
  assert.equal(frame(6000,false,true).matrix, first.matrix);
  goo.begin();
  assert.equal(goo.hudCount,0);
});

test('the world and HUD share a limited buffer without painting each other’s fields', () => {
  const pass = new GooPass(null,null,null,{});
  const camera = {sx:1,sy:1,nearest:Infinity,range:{a:1,b:2,c:3,d:4,split:5,open:6}};
  const field = {blend:.1,balls:[{center:[0,0,0],radius:1,color:[0,128,255]}]};
  const m = [1,0,0,0,0,1,0,0,0,0,1,15];
  assert.ok(pass.add(field,m,1,camera,true));
  assert.equal(camera.nearest,Infinity);
  const last = pass.data.slice(-84);
  m[11]=30;
  while (pass.add(field,m,1,camera)) {}
  assert.equal(camera.nearest,29);
  assert.equal(pass.hudCount,1);
  assert.equal(pass.count,LIMIT-1);
  assert.deepEqual(pass.data.slice(-84),last);
  const draws=[];
  const render = {setPipeline(){}, setBindGroup(){}, draw(...args){draws.push(args);}};
  pass.encode(render,{});
  pass.encodeHud(render);
  assert.deepEqual(draws,[[6,LIMIT-1],[6,1,0,LIMIT-1]]);
});

test('each controller input lights its own pixels without moving the code', () => {
  const pack = createPack(640,360,hud);
  const layout = titleLayout(pack,640,360,cells,hud);
  const at = padLayout(pack,640,360);
  assert.ok(at.x > layout.qr.x+layout.qr.w && at.y>180);
  assert.deepEqual(pack.overlaps(), []);
  const draw = makeGuestTitle(640,360,layout,cells,pair,at);
  const goo = new GooPass(null,null,null,{});
  const render = (input, still=false) => {
    goo.begin();
    const meshes = [];
    draw({scene:{goo},overlay:m=>meshes.push(m)},0,still,
      {buttons:0,LS:[0,0],RS:[0,0],LT:0,RT:0,...input});
    const [pad,lights,code] = meshes;
    return {pad,lights,code,fields:goo.data.slice()};
  };
  const idle=render({});
  for (let i=0;i<17;i++) {
    const pressed=render({buttons:1<<i,LT:Number(i===6),RT:Number(i===7),bump:1});
    assert.notDeepEqual(pressed.pad,idle.pad,'button '+i);
    assert.notDeepEqual(pressed.lights,idle.lights);
    assert.equal(pressed.code,idle.code);
  }
  for (const input of [{LS:[.006,0]}, {RS:[0,-.006]}])
    assert.notDeepEqual(render(input).pad,idle.pad,'light stick input moves a pixel immediately');
  for (const input of [{LS:[1,-1]},{RS:[-1,1]},{buttons:1<<12}]) {
    assert.notDeepEqual(render(input).fields,idle.fields);
    assert.deepEqual(render(input,true).fields,idle.fields);
  }
  assert.notDeepEqual(render({RT:.3}).pad,render({RT:.8}).pad);
});

const usb = '8BitDo 8BitDo Ultimate 2 Wireless Controller for PC (STANDARD GAMEPAD Vendor: 2dc8 Product: 310b)';
const xbox = 'Xbox Wireless Controller (STANDARD GAMEPAD Vendor: 045e Product: 0b13)';

test('title art follows the connected model, including both FF1 Ultimate 2 transports', () => {
  for (const id of [usb, '2dc8-310b-Controller', '8BitDo Ultimate 2 Wireless (Vendor: 0000 Product: 0000)',
    'Wireless (Vendor: 2dc8 Product: 6012)']) assert.equal(titlePadArt(id)?.sprite, 'ultimate2');
  for (const id of [xbox,'Xbox One','045e-0b12-Controller','Microsoft X-Box 360 pad'])
    assert.equal(titlePadArt(id)?.sprite, 'xbox');
  for (const id of ['8BitDo Ultimate 2C','8BitDo Ultimate 2C XInput','8BitDo M30','DualSense','Gamepad'])
    assert.equal(titlePadArt(id)?.sprite, undefined);
});

test('every control changes visible pixels inside the title slot on both controllers', () => {
  for (const id of [usb,xbox]) {
    const {sprite,ink} = titlePadArt(id);
    const render = (button=-1, axes=[0,0,0,0], lt=0, rt=0, colour) => {
      const pixels = new Uint32Array(62*38);
      function box(x,y,w,h,c) {
        assert.ok(x>=0 && y>=0 && w>0 && h>0 && x+w<=62 && y+h<=38);
        for(let j=y;j<y+h;j++) pixels.fill(c,j*62+x,j*62+x+w);
      }
      drawTitlePad(box,sprite,ink,colour,i=>i===button,...axes,lt,rt);
      return pixels;
    };
    const rest = render();
    assert.ok(rest.includes(id===usb ? 0x2bb4cc : 0x89ff69));
    for (const key of ['A','B','X','Y']) assert.ok(rest.includes(ink[key]));
    for (let i=0; i<18; i++)
      assert.notDeepEqual(render(i,undefined,i===6?11:0,i===7?11:0),rest,sprite+' button '+i);
    for (const axes of [[3,-3,0,0],[-3,3,0,0],[0,0,3,3],[0,0,-3,-3]])
      assert.notDeepEqual(render(-1,axes),rest);
    assert.notDeepEqual(render(-1,undefined,3,7),render(-1,undefined,7,3));
    assert.ok(render(-1,undefined,0,0,0x1f6fe0).includes(0x1f6fe0));
  }
});

test('a hot swap and a recolour redraw the title pad alone, even at rest', () => {
  const pack = createPack(640,360,hud);
  const layout = titleLayout(pack,640,360,cells,hud);
  const draw = makeGuestTitle(640,360,layout,cells,pair,padLayout(pack,640,360));
  const goo = new GooPass(null,null,null,{});
  const frame = (id,colour) => {
    goo.begin();
    const meshes = [];
    draw({scene:{goo},overlay:m=>meshes.push(m)},0,false,
      {id,colour,buttons:0,LS:[0,0],RS:[0,0],LT:0,RT:0});
    return meshes;
  };
  const [first,lights,code] = frame(usb);
  assert.equal(frame(usb)[0],first);
  const next = frame(xbox);
  assert.notDeepEqual(next[0],first);
  assert.notDeepEqual(frame(xbox,0x1f6fe0)[0],next[0]);
  assert.equal(next[1],lights);
  assert.equal(next[2],code);
});
