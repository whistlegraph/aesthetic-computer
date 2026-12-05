import test from 'node:test';
import assert from 'node:assert/strict';
import { wristThreats, wristPiece, wristPiecePixels } from '../wrist.mjs';

const wearer={x:0,y:2,z:0,yaw:0};
test('watch warnings follow the wearer, count vertical separation and keep the nearest contact per direction',()=>{
  const heads=[['front',0,2,12],['closer',0,2,6],['right',-3,2,0],['high',0,17,0],['back',0,2,-13]];
  const alert=wristThreats(wearer,heads);
  assert.equal(alert.lights,2|(3<<4)|(1<<8));
  assert.equal(alert.nearest,3);
  assert.equal(wristThreats(wearer,[heads[2]],270).lights,3);
  assert.deepEqual(wristThreats(wearer,[heads[3],['limit',14,2,0]]),{lights:0,nearest:null});
  assert.deepEqual(wristThreats(null,heads),{lights:0,nearest:null});
});
test('blips add a few warning pixels to the home wallpaper and leave explicitly opened apps alone',()=>{
  const piece=wristPiece();piece.boot();
  const draw=(tab,warningLights)=>{
    piece.set({tab,warningLights});return wristPiecePixels(piece,64).pixels;
  };
  const redCount=p=>{
    let n=0;for(let i=0;i<p.length;i+=4) if(p[i]===255&&p[i+1]===68&&p[i+2]===94)n++;
    return n;
  };
  const normal=redCount(draw('radio',0)),alert=redCount(draw('radio',3));
  assert.equal(alert-normal,5);
  assert.equal(redCount(draw('history',3)),redCount(draw('history',0)));
  piece.set({tab:'history',warningLights:0});const idle=piece.sig(0);
  piece.set({warningLights:3});assert.equal(piece.sig(0),idle);
});
