import assert from 'node:assert/strict';
import test from 'node:test';
import { gibT, rack } from '../gib-t-product.mjs';
import { gibGrid, gibHud } from '../midlife-view.mjs';
import { qrcode, ErrorCorrectLevel } from '../qr.mjs';

const sizes = Object.keys(gibT.variants);
const item = {price:'$'+gibT.cents/100,sizes,size:'5XL',open:true,input:'pad',tv:true};
const cells = qrcode('https://aesthetic.computer/api/gib-t/pay/'+'f'.repeat(40)+'/5XL',
  {errorCorrectLevel:ErrorCorrectLevel.M}).modules;
const inside = (b,outer) => b.x>=outer.x && b.y>=outer.y &&
  b.x+b.w<=outer.x+outer.w && b.y+b.h<=outer.y+outer.h;
const overlap = (a,b) => a.x<b.x+b.w && b.x<a.x+a.w && a.y<b.y+b.h && b.y<a.y+a.h;

test('Gib T fits the camera safe area with separate targets at each density',()=>{
  for (const [W,H,pixelScale,inset] of [
    [640,360,3,13], [320,360,3,9], [320,180,3,9], [240,135,2,8], // TV and split
    [195,422,2,10], [130,282,3,6], [98,211,4,6], [422,195,2,10], [146,266,4,5], // phone
    [960,540,2,4], [480,300,2,4], [260,160,2,4], [160,100,3,4], [60,38,8,4],
  ]) for (const input of ['pad','touch','keys']) for (const state of [
    {open:false}, {catalog:true,focusIndex:0}, {catalog:true,focusName:'close'},
    {catalog:true,focusName:'gib-pop',confirmPop:true,bops:12345}, {catalog:true,pop:true,bops:3},
    ...rack.filter(item=>item.catalog).flatMap(item=>[{enlarged:true,item},{item},{item,cells,pay:input!=='pad'}]),
    {open:false,localOnly:true}, {message:'Unavailable. Try again.'},
    {cells,pay:input!=='pad'}, {enlarged:true}, {focusName:'buy'}, {focusName:'close'}, {colorFocus:2},
  ]) {
    const layout = {W,H,pixelScale,safeX:inset,safeY:inset};
    const grid = gibGrid(layout,state.open!==false,!!state.cells,1,!!state.catalog);
    const {targets,region,mesh,unit,columns} = gibHud(grid,{...item,...state,input,tv:input==='pad'});
    const {safeX:x,safeY:y} = grid;
    const id = [W,H,input,region.id].join('/');
    assert.ok(inside(region,{x,y,w:grid.W-2*x,h:grid.H-2*y}),id);
    const boxes = Object.values(targets).flat();
    for (const [i,box] of boxes.entries()) {
      assert.ok(box.w>0 && box.h>0 && inside(box,region),id);
      assert.ok(Object.values(box).every(Number.isInteger),id);
      assert.ok(!boxes.slice(0,i).some(other=>overlap(box,other)),id);
    }
    if(state.catalog) {
      assert.equal(targets.items.length,3);
      assert.equal(targets.items.length,rack.length);
      assert.equal(targets.items.filter(t=>t.y===targets.items[0].y).length,columns);
      assert.ok(targets.pop);
      assert.ok(targets.close);
    } else if(state.open===false) {
      assert.deepEqual(Object.keys(targets),['offer']);
    } else if (state.cells) {
      assert.equal(targets.qr.w,targets.qr.h);
      assert.equal(targets.qr.w%(cells.length+8),0,'whole modules with a four module quiet zone');
      assert.equal(!!targets.action,state.pay);
    } else if (state.open!==false) {
      if (state.enlarged || state.item?.catalog) {
        assert.equal(targets.sizes,undefined);
        assert.equal(targets.colors,undefined);
      } else {
        assert.equal(targets.sizes.length,sizes.length);
        assert.equal(targets.colors.length,4);
      }
    }
    // Project the actual text, badges and panel vertices back to the HUD.
    for (let i=0;i<mesh.length;i+=6) {
      const px = grid.W/2-mesh[i], py = grid.H/2-mesh[i+1];
      if (px<region.x || px>region.x+region.w || py<region.y || py>region.y+region.h+2*unit)
        assert.fail(id+' clipped at '+px+','+py);
    }
  }
});

test('a portrait phone stacks three designs above a touch-sized footer',()=>{
  for (const [W,H] of [[106,170],[130,281],[195,422]]) {
    const layout={W,H,pixelScale:3,safeX:6,safeY:6};
    const grid=gibGrid(layout,true,false,1,true);
    const hud=gibHud(grid,{...item,catalog:true,input:'touch',tv:false,bops:12345});
    assert.equal(hud.columns,1);
    assert.ok(hud.unit*grid.pixelScale>=2);
    for(const target of [hud.targets.pop,hud.targets.close]) {
      assert.ok(target.h*grid.pixelScale>=44);
      assert.ok(target.y>=hud.targets.items.at(-1).y+hud.targets.items.at(-1).h);
    }
  }
});

test('TV enlarges the offer and leaves the exit clear at HD and 4K',()=>{
  for (const pixelScale of [3,6]) {
    const layout = {W:640,H:360,safeX:13,safeY:13,pixelScale};
    assert.equal(gibGrid(layout,true,false),layout);
    const button = options => gibHud(layout,{...item,open:false,...options}).targets.offer;
    assert.equal(button({}).h,2*button({input:'keys',tv:false}).h);
    assert.ok(button({}).x>layout.W/2);
  }
});
