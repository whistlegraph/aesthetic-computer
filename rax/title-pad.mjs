// The title's 62 × 38 pixel controllers. Colours come from Slab's
// PadOverlays.swift via pad-art. One pixel here is one whole HUD unit.
import { BUTTON, ULTIMATE_2_USB } from './gamepad.mjs';
import { ultimate2Ink, xboxInk } from './pad-art.mjs';

// The title distinguishes the Ultimate 2 from the 2C. The Bluetooth
// model can arrive with a zeroed vendor and product, but keeps its name.
export function titlePadArt(id = '') {
  if (ULTIMATE_2_USB.test(id) || /\b2dc8(?:\s+product:\s*|[-:])6012\b|\b8bitdo ultimate 2\b/i.test(id))
    return { sprite:'ultimate2', ink:ultimate2Ink };
  if (/045e|x-?box|xinput/i.test(id) && !/8bitdo|2dc8/i.test(id))
    return { sprite:'xbox', ink:xboxInk };
}

const line = 0x1a102e, paper = 0xfffaff, pink = 0xff80aa, gold = 0xffdf55;
const mix = (a,b,t) => [16,8,0].reduce((c,k) =>
  c | (Math.round(((a>>k)&255)*(1-t) + ((b>>k)&255)*t)<<k), 0);

// Each row steps in by this many pixels on both sides of a round cap.
const circles = [ [0], [1,0,1], [1,0,0,0,1], [2,1,0,0,0,1,2],
  [3,1,1,0,0,0,1,1,3], [3,2,1,0,0,0,0,0,1,2,3], [4,2,1,1,0,0,0,0,0,1,1,2,4] ];

export function drawTitlePad(box, sprite, ink, colour, on, lx, ly, rx, ry, lt, rt) {
  const blue = sprite === 'ultimate2';
  const base = colour ?? ink.o;
  const light = ((base>>16)*3 + ((base>>8)&255)*6 + (base&255)) > 1150;
  const shell = colour ?? (blue ? base : mix(base,0xbbb6ed,.17));
  const hi = mix(shell,paper,blue ? .42 : .3), low = mix(shell,line,.48);
  const edge = blue ? 0xc6ffff : 0xe4dcff;
  const ring = blue ? 0x7ae8f0 : 0xa4a1bc;
  const glow = blue ? 0x1389ff : 0x9aff72;
  const shoulder = blue ? 0xe3e8ea : 0x555368;

  // Combine equal-width rows so the mesh only needs a few rectangles per cap.
  function disc(x,y,r,c) {
    const rows = circles[r];
    for (let j=0, end; j<rows.length; j=end) {
      end = j+1;
      while (rows[end]===rows[j]) end++;
      box(x-r+rows[j],y-r+j,2*(r-rows[j])+1,end-j,c);
    }
  }
  function pill(x,y,w,h,c) {
    box(x+1,y,w-2,h,c);
    box(x,y+1,w,h-2,c);
  }
  function both(x,y,w,h,c) {
    box(x,y,w,h,c);
    box(62-x-w,y,w,h,c);
  }

  // Draw the same profile in three passes for the rim, keyline and shell.
  // Each step gives the outside edge, row, height and inside edge of a grip.
  function body(pad,c) {
    function step(x,y,h,end=31) {
      if (end===31) box(x-pad,y-pad,62-2*x+2*pad,h+2*pad,c);
      else both(x-pad,y-pad,end-x+2*pad,h+2*pad,c);
    }
    step(10,8,1);
    step(8,9,2);
    step(6,11,2);
    step(5,13,3);
    step(4,16,4);
    step(3,20,4);
    step(blue ? 3 : 2,24,4);
    step(blue ? 3 : 2,28,2,24);
    step(blue ? 3 : 2,30,1,20);
    step(3,31,2,17);
    step(4,33,1,16);
    step(5,34,1,14);
    step(7,35,1,12);
  }
  body(2,edge);
  body(1,line);
  body(0,shell);
  box(10,8,42,1,hi);
  both(8,9,4,1,hi);
  both(6,11,3,2,hi);
  both(5,13,2,4,hi);
  both(4,17,1,6,hi);
  both(7,11,2,1,paper);
  both(6,12,1,2,paper);
  both(blue ? 3 : 2,25,1,6,low);
  both(3,31,2,2,low);
  both(4,33,12,1,low);
  both(5,34,9,1,low);
  both(7,35,5,1,low);
  both(14,31,3,2,low);
  both(17,29,3,2,low);
  box(20,27,22,1,low);
  both(20,28,4,2,low);
  both(6,24,1,3,hi);
  both(5,25,3,1,hi);
  both(6,25,1,1,paper);

  // Trigger pressure grows inwards. The bumpers sink a pixel on a press.
  for (const right of [false,true]) {
    const x = right ? 41 : 10, amount = right ? rt : lt;
    const down = on(right ? BUTTON.RB : BUTTON.LB);
    pill(x-2,0,15,8,line);
    pill(x-1,1,13,5,shoulder);
    box(x,1,11,1,edge);
    if (amount) {
      const start = right ? x+11-amount : x;
      box(start,1,amount,4,glow);
      box(start,1,amount,1,blue ? ring : paper);
    }
    const y = down ? 5 : 4;
    const left = x - (blue || !right ? 4 : 7);
    pill(left,y,blue ? 19 : 22,4,line);
    box(left+1,y+1,blue ? 17 : 20,2,down ? gold : shoulder);
    box(left+2,y+1,blue ? 15 : 18,1,down ? paper : edge);
  }
  if (blue) {
    both(25,4,5,4,line);
    both(26,5,3,2,shoulder);
  }

  function stick(x,y,dx,dy,click) {
    const active = dx || dy || click;
    disc(x,y,6,line);
    disc(x,y,5,active ? glow : ring);
    disc(x,y,4,low);
    x += dx;
    y += dy;
    disc(x,y+1,3,line);
    disc(x,y,4,click ? paper : line);
    disc(x,y,3,click ? gold : ink.s);
    disc(x,y,2,click ? 0xff923e : mix(ink.s,line,.24));
    box(x-1,y-2,3,1,click ? paper : mix(ink.s,paper,.54));
    box(x-2,y-1,1,1,paper);
    if (click) box(x-1,y,3,1,paper);
  }
  stick(13,15,lx,ly,on(BUTTON.L3));
  stick(39,24,rx,ry,on(BUTTON.R3));

  // A white cross on the Ultimate, a faceted disc on the Xbox.
  const x = 21, y = 24;
  if (!blue) {
    disc(x,y,6,line);
    disc(x,y,5,0xb2aec7);
    box(x-3,y-4,7,1,ring);
    box(x-4,y-3,1,7,ring);
  }
  box(x-2,y-6,5,13,line);
  box(x-6,y-2,13,5,line);
  box(x-1,y-5,3,11,ink['+']);
  box(x-5,y-1,11,3,ink['+']);
  box(x-1,y-5,3,1,paper);
  box(x-5,y-1,4,1,hi);
  box(x+2,y-1,4,1,hi);
  box(x-1,y+4,3,2,mix(ink['+'],line,.32));
  box(x,y,1,1,low);
  for (const [button,i,j] of [[BUTTON.DUP,0,-4],[BUTTON.DDOWN,0,4],[BUTTON.DLEFT,-4,0],[BUTTON.DRIGHT,4,0]]) {
    if (!on(button)) continue;
    box(x+i-2,y+j-2,5,5,paper);
    box(x+i-1,y+j-1,3,3,gold);
    box(x+i,y+j,1,1,line);
  }

  function button(x,y,key) {
    const down = on(BUTTON[key]);
    disc(x,y+1,3,line);
    disc(x,y,3,down ? paper : line);
    disc(x,y,2,down ? mix(ink[key],paper,.42) : ink[key]);
    if (down) {
      box(x-1,y,3,1,paper);
      box(x,y-1,1,3,paper);
    } else {
      box(x-1,y+2,3,1,mix(ink[key],line,.4));
      box(x-1,y-1,2,1,paper);
    }
  }
  button(48,11,'Y');
  button(42,16,'X');
  button(54,16,'B');
  button(48,21,'A');

  const home = on(BUTTON.HOME);
  disc(30,10,4,home ? gold : line);
  disc(30,10,3,home ? paper : blue ? ink.h : 0x89ff69);
  if (blue) {
    box(29,8,3,5,home ? 0x1976b8 : 0x17587f);
    box(30,9,1,1,ink.h);
    box(30,11,1,1,ink.h);
  } else {
    for (let i=-2;i<=2;i++) {
      box(30+i,10+i,1,1,0x1f4a48);
      box(30+i,10-i,1,1,0x1f4a48);
    }
  }

  // View and Menu wink independently. Share opens the smile.
  const face = light ? line : paper;
  for (const right of [false,true]) {
    const x = right ? 35 : 25;
    if (on(right ? BUTTON.START : BUTTON.VIEW)) {
      box(x-2,17,5,1,gold);
      box(x-1,16,3,1,paper);
    } else {
      box(x-1,14,3,4,face);
      box(x-1,14,1,1,light ? paper : line);
      box(x,15,1,1,light ? hi : low);
    }
    box(right ? 36 : 23,18,2,1,pink);
  }
  box(28,18,1,2,face);
  box(32,18,1,2,face);
  box(29,20,3,1,face);
  if (on(17) || on(BUTTON.A)) {
    pill(28,18,5,5,face);
    box(29,19,3,3,line);
    box(29,21,3,1,pink);
  }
}
