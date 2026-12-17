import { gibT, proof, shirtFor } from './gib-t-product.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { gibHud, gibGrid } from './midlife-view.mjs';

import { menuStep, menuStick } from './menu-controls.mjs';

const api = 'https://aesthetic.computer/api/gib-t';
const sizes = Object.keys(gibT.variants);
const price = '$'+gibT.cents/100;

// Native controls handle focus, activation and the unmodified shirt proof.
// Only the HUD paints their labels. Hit boxes follow the actual seat canvas,
// including its offset under the prompt and the FF1's shared display.
function place(element, box, scale, left = 0, top = 0) {
  Object.assign(element.style,{
    left:left+box.x*scale+'px', top:top+box.y*scale+'px',
    width:box.w*scale+'px', height:box.h*scale+'px',
  });
}

// The swimmer can ignore the shop entirely. No image leaves the canvas
// until the player asks for a phone link or starts checkout.
// The dialog owns focus in a single browser pane. The shop is painted
// on the player's HUD grid. Only Show QR or Checkout uploads a frame.
export function createGibShop({ canvas, send, release, resume, useControls, localOnly=false }) {
  const offer=document.createElement('button');
  offer.id='gib-offer';
  offer.hidden=true;
  offer.setAttribute('aria-haspopup','dialog');
  offer.setAttribute('aria-label',localOnly?'View death print':'Buy Gib T, '+price);
  const arrows=localOnly?[]:[-1,1].map(step=>{
    const button=document.createElement('button');
    button.className='gib-arrow';
    button.setAttribute('aria-label',step<0?'Previous item':'Next item');
    button.hidden=true;
    button.onclick=()=>cycle(step);
    button.onpointerdown=e=>useControls(e.pointerType==='mouse'?'mouse':'touch');
    return button;
  });
  const dialog=document.createElement('dialog');
  dialog.id='gib-shop';
  dialog.setAttribute('aria-label','Gib T, '+price);
  dialog.setAttribute('aria-describedby','gib-terms');
  dialog.innerHTML=`
    <p class="visually-hidden" id="gib-terms">Your death frame on a Bella + Canvas 3001.
      Printed by Printful. US shipping included. Tax extra.</p>
    <button class="proof" aria-label="Enlarge death frame" aria-pressed="false">
      <span class="garment"></span>
    </button>
    <div class="sizes" role="group" aria-label="Unisex shirt size"></div>
    <button class="buy"></button>
    <a class="pay" rel="noopener noreferrer" target="_blank" hidden>Open Stripe</a>
    <div class="qr" role="img" hidden aria-label="Scan with your phone to choose a size and pay"></div>
    <button class="close" aria-label="Back to the Gib Room">Back</button>
    <div class="message visually-hidden" role="status" aria-live="polite"></div>`;
  const ink = document.createElement('canvas');
  ink.id = 'gib-ink';
  ink.hidden = true;
  ink.setAttribute('aria-hidden','true');
  document.body.append(ink,offer,...arrows,dialog);

  const get=selector=>dialog.querySelector(selector);
  const image=get('.proof'), buy=get('.buy'), pay=get('.pay'), back=get('.close');
  const code=get('.qr'), message=get('.message'), choices=get('.sizes');
  let current=null, size=null, tv=false, consoleMode=false, pending=null, relock=false, expiry;
  let cells=null, hud, drawn;
  let zoomed=false, beforeZoom, column=1, releasing=false, stick=menuStick();
  const buttons=sizes.map(value=>{
    const button=document.createElement('button');
    button.textContent=value;
    button.onclick=()=>choose(value);
    choices.append(button);
    return button;
  });
  const rows=[buttons.slice(0,3),buttons.slice(3,6),buttons.slice(6)];
  // The Steam launcher can view the artwork without any purchase surface,
  // outbound link, ticket request or upload.
  if(localOnly) {
    dialog.setAttribute('aria-label','Your raX death print');
    dialog.removeAttribute('aria-describedby');
    for(const node of [get('#gib-terms'),choices,buy,pay,code]) node.remove();
  }
  const focus=node=>node.focus({preventScroll:true});
  for(const node of [offer,dialog]) {
    node.addEventListener('pointerdown',e=>useControls(e.pointerType==='mouse'?'mouse':'touch'));
  }
  dialog.addEventListener('focusin',e=>{
    const index=buttons.indexOf(e.target);
    if(index>=0) column=index%3;
  });
  function cycle(step) {
    if (!current || localOnly || dialog.open) return;
    current.select(current.index+step);
    size=null;
    drawn=null;
    resetLink();
  }
  function controls() {
    choices.hidden=zoomed || tv;
    image.hidden=!!cells;
    buy.hidden=localOnly || zoomed || !code.hidden || !pay.hidden;
    buy.textContent=pending?'Preparing...':tv?'Show QR':size?'Checkout':'Choose size';
    buy.disabled=!!pending || (!tv&&!size);
    buttons.forEach(b=>{
      b.disabled=!!pending;
      b.setAttribute('aria-pressed',String(b.textContent===size));
      b.tabIndex=b.textContent===(size || 'M') ? 0 : -1;
    });
    image.disabled=!!pending || !code.hidden;
    back.setAttribute('aria-label',zoomed&&!localOnly&&!current?.sample?'Back to shirt':'Back to the Gib Room');
    drawn=null;
  }
  function resetLink() {
    clearTimeout(expiry);
    code.hidden=pay.hidden=true;
    cells=null;
    pay.removeAttribute('href');
    message.textContent='';
  }
  function choose(value) {
    if(pending || tv) return;
    size=value;
    resetLink();
    controls();
    if(size) focus(buy);
  }
  function zoom(on) {
    if(localOnly || current?.sample || pending || !code.hidden) return;
    if(on) beforeZoom=document.activeElement;
    pay.hidden=on || !pay.hasAttribute('href');
    zoomed=on;
    image.classList.toggle('zoom',on);
    image.setAttribute('aria-pressed',String(on));
    image.setAttribute('aria-label',on?'See shirt':'Enlarge death frame');
    controls();
    focus(on?image:beforeZoom || image);
  }
  function open() {
    if(!current || offer.hidden || dialog.open) return;
    relock=document.pointerLockElement===canvas;
    release();
    stick=menuStick();
    const { patch, item, sample } = current;
    const frame=sample || current.canvas;
    const preview=localOnly || !!sample;
    get('.garment').innerHTML=preview?'':shirtFor(item.color);
    dialog.setAttribute('aria-label',localOnly?'Your raX death print':sample?item.name+' preview':item.name+' Gib T, '+price);
    if(!localOnly) {
      if(sample) dialog.removeAttribute('aria-describedby');
      else dialog.setAttribute('aria-describedby','gib-terms');
    }
    frame.className = 'frame';
    frame.setAttribute('aria-label',sample?item.name+' preview':'Your raX death frame');
    const percent = n => n/proof.size*100+'%';
    Object.assign(frame.style,{
      left:percent(proof.left+patch.left/10), top:percent(proof.top+patch.top/10),
      width:percent(patch.width/10), height:percent(patch.height/10),
    });
    get('.garment').append(frame);
    offer.hidden=true;
    for(const arrow of arrows) arrow.hidden=true;
    if(preview) {
      zoomed=true;
      image.classList.add('zoom');
      image.setAttribute('aria-pressed','true');
      image.setAttribute('aria-label',sample?'Close preview':'Close death print');
    }
    controls();
    // A modal in the first seat would make the other seats' frames inert.
    if(consoleMode || document.documentElement.classList.contains('rax-split')) dialog.show();
    else dialog.showModal();
    if(relock) document.exitPointerLock();
    focus(preview?back:tv?buy:buttons[sizes.indexOf(size || 'M')]);
  }
  function close(restore=true) {
    if(!dialog.open) return;
    const request=pending;
    pending=null;
    request?.abort();
    resetLink();
    zoomed=false;
    image.classList.remove('zoom');
    image.setAttribute('aria-pressed','false');
    image.setAttribute('aria-label','Enlarge death frame');
    dialog.close();
    image.querySelector('canvas')?.remove();
    if(restore) {
      offer.hidden=!current;
      canvas.focus({preventScroll:true});
      if(relock) resume();
    }
    relock=false;
    drawn=null;
  }
  const backOne=()=>zoomed&&!localOnly&&!current?.sample?zoom(false):close();
  image.onclick=()=>localOnly||current?.sample?close():zoom(!zoomed);
  offer.onclick=open;
  back.onclick=backOne;
  dialog.oncancel=e=>{e.preventDefault();backOne();};

  async function checkout() {
    if(localOnly||(!tv&&!size)||pending||!current?.item.color||!dialog.open||zoomed||buy.hidden) return;
    const frame=current, phone=tv, choice=size;
    const request=pending=new AbortController();
    let failure = 'Game timed out. Retry.';
    const timeout=setTimeout(()=>request.abort(),30000);
    const active=()=>pending===request && current===frame && !request.signal.aborted;
    message.textContent='';
    controls();
    try {
      const ticket=await new Promise(resolve=>{
        request.resolve=resolve;
        request.signal.addEventListener('abort',()=>resolve(null),{once:true});
        const ask=()=>{
          if (!active()) return;
          if (!send({type:'gib-t',life:frame.life,color:frame.item.color})) {
            if (++attempts < 6) setTimeout(ask,200);
            else { failure='Game offline. Retry.'; resolve(null); }
          }
        };
        let attempts=0;
        ask();
      });
      if(request.denied) failure='Reopen Gib T.';
      if(!ticket || !active()) throw Error();
      failure='Print failed. Retry.';
      const blob=frame.png ?? await new Promise(resolve=>frame.canvas.toBlob(resolve,'image/png'));
      if(!blob || !active()) throw Error();
      frame.png=blob; // Reuse the exact approved bytes on a retry.
      failure='Upload failed. Retry.';
      const endpoint=phone ? new URL('./gib-t/phone',import.meta.url) : api+'/'+choice;
      const response=await fetch(endpoint,{
        method:'POST',body:blob,headers:{Authorization:'Bearer '+ticket},
        credentials:'omit',referrerPolicy:'no-referrer',signal:request.signal,
      });
      if (!response.ok) {
        failure=({400:'Invalid print.',403:'Reopen Gib T.',409:'New print needed.',
          413:'Print too large.',502:'Phone link failed.',503:'Shop offline. Retry.'})[response.status] ||
          'Upload error '+response.status+'.';
        throw Error();
      }
      failure=phone?'Phone link failed.':'Checkout failed.';
      const {url,expiresIn}=await response.json();
      if(!active() || typeof url!=='string') throw Error();
      if(phone) {
        if(!url.startsWith(api+'/choose/') || !/^[\w-]{54}$/.test(url.slice((api+'/choose/').length)) ||
           !Number.isInteger(expiresIn) || expiresIn<=0 || expiresIn>600) throw Error();
        cells=qrcode(url,{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
        code.hidden=false;
        message.textContent='Scan to choose a size on your phone. The link lasts ten minutes.';
        expiry=setTimeout(()=>{
          resetLink();
          message.textContent='Code expired. Try again.';
          controls();
          focus(buy);
        },expiresIn*1000);
        focus(back);
      } else {
        const path=api+'/pay/';
        if(!url.startsWith(path)||!new RegExp('^[a-f0-9]{40}/'+choice+'$').test(url.slice(path.length))) throw Error();
        // Stay in the game through setup. Leave a real link in place if
        // the browser blocks the new tab after the asynchronous upload.
        pay.href=url;
        pay.hidden=false;
        focus(pay);
        pay.click();
      }
    } catch {
      if(request===pending) message.textContent=failure;
    } finally {
      clearTimeout(timeout);
      if(request===pending) {
        pending=null;
        controls();
        if(!buy.hidden) focus(buy);
      }
    }
  }
  buy.onclick=checkout;

  function move(direction) {
    const grid=zoomed?[[image],[back]]:!code.hidden||pending?[[back]]:
      [[image],...tv?[]:rows,...!pay.hidden?[[pay]]:buy.disabled?[]:[[buy]],[back]];
    focus(menuStep(grid,document.activeElement,direction,column));
  }
  function activate() {
    const node=document.activeElement;
    if(dialog.contains(node) && node.matches('button:not(:disabled),a[href]') && !node.closest('[hidden]')) node.click();
  }
  return {
    get open(){return dialog.open;},
    get label(){
      if(!current) return '';
      if(current.sample) return current.item.name+' preview. '+(dialog.open?'Back to change item.':'Left or right to browse.');
      if(localOnly) return dialog.open?'Death print. B or Escape closes.':'Gib Room. View your print with X, F, E or a tap.';
      return dialog.open?'Gib T. Move with the D-pad, left stick or arrows. A, R3 or Enter selects. B or Escape goes back.':
        'Gib Room. Preview your Gib T with X, F, E or a tap. Left or right to browse. ' +
        (current.kind==='air'?'Drop through the floor to return.':'Swim back through the ring to return.');
    },
    ticket(data) {
      if(pending && current?.life===data.life && current.item.color===(data.color ?? 'black')) {
        if (!data.ticket) pending.denied=true;
        pending.resolve(data.ticket);
      }
    },
    show(frame, layout) {
      if (!current && !frame) return;
      if (frame !== current) {
        close(false);
        current = frame;
        size=null;
        resetLink();
        hud = drawn = null;
        ink.hidden = true;
        if (ink.width) ink.width = 0;
        offer.hidden = !frame;
        for(const arrow of arrows) arrow.hidden=!frame;
      }
      if (!current) return;
      const {W,H,safeX,safeY,pixelScale,pointerBox,tvMode,input,padLayout} = layout;
      consoleMode = layout.consoleMode;
      // A console uses phone checkout even when a mouse wakes it. A browser
      // with an idle pad can still follow a deliberate tap to Stripe.
      const device = consoleMode ? 'pad' : input;
      if (!dialog.open) tv = consoleMode || (tvMode && device === 'pad');
      const focusIndex = buttons.indexOf(document.activeElement);
      const focusName = document.activeElement?.className;
      const key = [W,H,safeX,safeY,pixelScale,devicePixelRatio,pointerBox.left,pointerBox.top,device,padLayout,tv,
        dialog.open,size,zoomed,focusIndex,focusName,!!pending,message.textContent,buy.hidden,pay.hidden].join('|');
      if (drawn === key) return hud;
      const {left,top} = pointerBox;
      const grid = gibGrid(layout,dialog.open,!!cells,devicePixelRatio);
      const scale = grid.pixelScale;
      // When even one dot per game pixel would crop the controls, draw the
      // same rectangles on a finer transparent layer in just this pane.
      let paint;
      ink.hidden = grid === layout;
      if (!ink.hidden) {
        ink.width = grid.W;
        ink.height = grid.H;
        place(ink,{x:0,y:0,w:grid.W,h:grid.H},scale,left,top);
        const ctx = ink.getContext('2d');
        paint = () => (x,y,z,w,h,c) => {
          ctx.fillStyle = '#'+c.toString(16).padStart(6,'0');
          ctx.fillRect(ink.width/2-x-w,ink.height/2-y-h,w,h);
        };
      }
      hud = gibHud(grid,
        {tv, localOnly, item:current.item, input:device, price, sizes, size, cells, enlarged:zoomed, open:dialog.open, focusIndex, focusName,
          pending:!!pending, message:message.textContent, pay:!pay.hidden},paint);
      if (paint) for (const dim of ['x','y','w','h']) hud.region[dim] *= scale/pixelScale;
      const {targets,unit} = hud;
      const element = dialog.open ? dialog : offer;
      element.style.setProperty('--gib-dot',unit*scale+'px');
      if (dialog.open) {
        place(dialog,{x:0,y:0,w:W,h:H},pixelScale,left,top);
        place(back,targets.close,scale);
        if (targets.proof) place(image,targets.proof,scale);
        if (targets.sizes) buttons.forEach((b,i)=>place(b,targets.sizes[i],scale));
        if (targets.action) place(buy.hidden ? pay : buy,targets.action,scale);
        if (targets.qr) {
          place(code,targets.qr,scale);
          code.hidden = false;
        }
      } else {
        place(offer,targets.offer,scale,left,top);
        if (!localOnly) {
          offer.setAttribute('aria-label',current.sample?'Preview '+current.item.name:'Try '+current.item.name+' Gib T, '+price);
          for(const [i,node] of arrows.entries()) {
            node.hidden=false;
            place(node,i?targets.next:targets.previous,scale,left,top);
          }
        }
      }
      drawn = key;
      return hud;
    },
    key(e) {
      if((e.target===offer || arrows.includes(e.target)) && ['Enter','NumpadEnter','Space'].includes(e.code)) {
        e.stopPropagation();
        return true;
      }
      if(!dialog.open) {
        if(offer.hidden || e.metaKey || e.ctrlKey || e.altKey) return false;
        if(!localOnly && ['ArrowLeft','ArrowRight'].includes(e.code)) {
          if(!e.repeat) cycle(e.code==='ArrowLeft'?-1:1);
        } else if(['KeyF','KeyE'].includes(e.code)) {
          if(!e.repeat) open();
        } else return false;
      } else {
        if(e.code==='BracketLeft' || e.code==='BracketRight') return false;
        if(e.code==='Tab' || e.metaKey || e.ctrlKey || e.altKey) {e.stopPropagation();return true;}
        if(e.code.startsWith('Arrow')) move(e.code.slice(5));
        else if(!e.repeat) {
          if(e.code==='Escape' || e.code==='Backspace') backOne();
          else if(e.code==='Enter' || e.code==='Space' || e.code==='NumpadEnter') activate();
          else if(e.code==='KeyZ') zoom(!zoomed);
        }
      }
      e.preventDefault();
      e.stopImmediatePropagation();
      return true;
    },
    pad(input) {
      // A rises and B dives. Never transfer a held menu press to the swimmer.
      if(releasing && (input.backHeld || input.hold || input.zoomHeld)) return true;
      releasing=false;
      if(!dialog.open) {
        if(offer.hidden) return false;
        if(!localOnly && (input.dleft || input.dright)) {
          useControls('pad');
          cycle(input.dleft?-1:1);
          return true;
        }
        if(!input.prompt) return false;
        useControls('pad');
        open();
      } else if(input.cancel) {
        releasing=true;
        backOne();
      } else if(input.zoomClick || input.prompt) zoom(!zoomed);
      else if(input.select) {
        activate();
        releasing=!dialog.open;
      } else {
        const direction=stick(input);
        if(direction) move(direction);
      }
      return true;
    },
  };
}
