import { gibT, proof, shirtFor, orderable, oneSize, rack, shirtColors, shopName } from './gib-t-product.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { gibHud, gibGrid } from './midlife-view.mjs';
import { POP_COST } from './pop.mjs';

import { menuStep, menuStick } from './menu-controls.mjs';

const api = 'https://aesthetic.computer/api/gib-t';
const sizes = Object.keys(gibT.variants);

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
// on the player's HUD grid. Only requesting a code or checkout uploads a gib pic.
export function createGibShop({ canvas, send, release, resume, useControls, localOnly=false, handheld=()=>false, sound=()=>{} }) {
  const offer=document.createElement('button');
  offer.id='gib-offer';
  offer.hidden=true;
  offer.setAttribute('aria-haspopup','dialog');
  offer.setAttribute('aria-label',localOnly?'View gib pic':'Gib shop');
  const items=localOnly?[]:rack;
  const productButton=(item,name,select)=>{
    const button=document.createElement('button');
    button.className=name;
    button.dataset.sku=item.sku;
    button.setAttribute('aria-label',shopName(item)+
      (item.sku==='pop'?', '+POP_COST+' bops':', $'+item.cents/100));
    button.setAttribute('aria-haspopup','dialog');
    button.hidden=true;
    button.onclick=select;
    button.onpointerdown=e=>useControls(e.pointerType==='mouse'?'mouse':'touch');
    return button;
  };
  const displays=items.map((item,i)=>productButton(item,'gib-wall',()=>open(i)));
  if(!localOnly) displays.push(productButton({sku:'pop',name:'Pop'},'gib-wall',()=>open(items.length)));
  const tiles=items.map((item,i)=>productButton(item,'gib-product',()=>preview(i)));
  const pop=document.createElement('button');
  pop.className='gib-pop';
  pop.hidden=true;
  const catalogButtons=localOnly?[]:[...tiles,pop];
  const dialog=document.createElement('dialog');
  dialog.id='gib-shop';
  dialog.innerHTML=`
    <p class="visually-hidden" id="gib-terms">Your gib pic on a Bella + Canvas 3001.
      Printed by Printful. US shipping included. Tax extra.</p>
    <button class="proof" aria-label="Enlarge gib pic" aria-pressed="false">
      <span class="garment"></span>
    </button>
    <div class="colors" role="group" aria-label="Shirt color"></div>
    <div class="sizes" role="group" aria-label="Unisex shirt size"></div>
    <button class="buy"></button>
    <a class="pay" rel="noopener noreferrer" target="_blank" hidden>Open Stripe</a>
    <div class="qr" role="img" hidden aria-label="Scan to pay"></div>
    <button class="close" aria-label="Back to the Gib Room">Back</button>
    <div class="message visually-hidden" role="status" aria-live="polite"></div>`;
  const ink = document.createElement('canvas');
  ink.id = 'gib-ink';
  ink.hidden = true;
  ink.setAttribute('aria-hidden','true');
  dialog.prepend(...catalogButtons);
  const layer=document.createElement('div');
  layer.className='gib-displays';
  layer.append(...displays);
  document.body.append(ink,layer,offer,dialog);

  const get=selector=>dialog.querySelector(selector);
  const image=get('.proof'), buy=get('.buy'), pay=get('.pay'), back=get('.close');
  const code=get('.qr'), message=get('.message'), choices=get('.sizes');
  const palette=get('.colors');
  let current=null, size=null, mobile=false, tv=false, consoleMode=false, pending=null, relock=false, expiry;
  let cells=null, hud, drawn, catalog=false, fromCatalog=false;
  const links=new Map();
  const gear=()=>!!current?.item.catalog;
  const cost=()=>'$'+current.item.cents/100;
  let zoomed=false, beforeZoom, column=1, releasing=false, stick=menuStick();
  const buttons=sizes.map(value=>{
    const button=document.createElement('button');
    button.textContent=value;
    button.onclick=()=>choose(value);
    choices.append(button);
    return button;
  });
  const rows=[buttons.slice(0,3),buttons.slice(3,6),buttons.slice(6)];
  const colors=shirtColors.map(shirt=>{
    const button=document.createElement('button');
    button.setAttribute('aria-label',shirt.name);
    button.onclick=()=>{
      if(!current || pending || gear() || catalog || zoomed || cells) return;
      sound('size');
      resetLink();
      preview(current.index,shirt);
      focus(button);
    };
    palette.append(button);
    return button;
  });
  // The Steam launcher can view the artwork without any purchase surface,
  // outbound link, ticket request or upload.
  if(localOnly) {
    dialog.setAttribute('aria-label','Your raX gib pic');
    dialog.removeAttribute('aria-describedby');
    for(const node of [get('#gib-terms'),palette,choices,buy,pay,code]) node.remove();
  }
  const focus=node=>node.focus({preventScroll:true});
  let bops=0, ownsPop=false, confirmPop=false;
  function popLabel() {
    const label=ownsPop?'Pop, owned':(confirmPop?'Confirm Pop':'Pop')+', '+POP_COST+' bops. You have '+bops+'.';
    pop.setAttribute('aria-label',label);
    pop.setAttribute('aria-disabled',String(ownsPop || bops<POP_COST));
    drawn=null;
  }
  pop.onblur=()=>{ if(confirmPop) { confirmPop=false; popLabel(); } };
  pop.onclick=()=>{
    if (!current || !catalog || ownsPop) return;
    if (bops<POP_COST) {
      sound('error');
      message.textContent='You need '+(POP_COST-bops)+' more bops for Pop.';
      return;
    }
    if (confirmPop) send({type:'buy-pop',life:current.life});
    else sound('open');
    confirmPop=!confirmPop;
    popLabel();
  };
  for(const node of [offer,dialog]) {
    node.addEventListener('pointerdown',e=>useControls(e.pointerType==='mouse'?'mouse':'touch'));
  }
  dialog.addEventListener('focusin',e=>{
    const index=buttons.indexOf(e.target);
    if(index>=0) column=index%3;
  });
  function controls() {
    // Wait for the camera to place the grid before showing any hit areas.
    // A phone can rotate between opening the dialog and the next frame.
    for(const tile of catalogButtons) tile.hidden=true;
    palette.hidden=choices.hidden=catalog || zoomed || gear() || !!cells;
    colors.forEach((b,i)=>{
      const chosen=current.item===shirtColors[i];
      b.disabled=!!pending;
      b.setAttribute('aria-pressed',String(chosen));
      b.tabIndex=chosen?0:-1;
    });
    image.hidden=catalog || !!cells;
    buy.hidden=catalog || localOnly || zoomed || !code.hidden || !pay.hidden;
    buy.textContent=pending?'Preparing...':!orderable(current.item)?(mobile?'Zoom':'Scan preview'):
      !gear() && !size?'Pick size':tv?'Get QR':'Checkout';
    buy.disabled=!!pending || (!gear() && !size);
    buttons.forEach(b=>{
      b.disabled=!!pending;
      b.setAttribute('aria-pressed',String(b.textContent===size));
      b.tabIndex=b.textContent===(size || 'M') ? 0 : -1;
    });
    image.disabled=!!pending || !code.hidden;
    back.setAttribute('aria-label',zoomed&&!localOnly?'Back to item':fromCatalog&&!catalog?'Back to Gib shop':'Back to the Gib Room');
    drawn=null;
  }
  function resetLink() {
    clearTimeout(expiry);
    code.hidden=pay.hidden=true;
    cells=null;
    pay.removeAttribute('href');
    code.replaceChildren();
    pay.textContent='Open Stripe';
    message.textContent='';
  }
  function choose(value) {
    if(pending || gear()) return;
    sound('size');
    size=value;
    resetLink();
    controls();
    if(size) focus(buy);
  }
  function zoom(on) {
    if(localOnly || catalog || pending || !code.hidden) return;
    sound(on?'zoom':'back');
    if(on) beforeZoom=document.activeElement;
    pay.hidden=on || !pay.hasAttribute('href');
    zoomed=on;
    image.classList.toggle('zoom',on);
    image.setAttribute('aria-pressed',String(on));
    image.setAttribute('aria-label',on?'See item':'Enlarge gib pic');
    controls();
    focus(on?image:beforeZoom || image);
  }
  let catalogStart;
  function showCatalog(start=tiles[current.index]) {
    catalogStart=start;
    catalog=true;
    confirmPop=false;
    popLabel();
    dialog.setAttribute('aria-label','Gib shop');
    dialog.removeAttribute('aria-describedby');
    tiles.forEach((tile,i)=>{
      const item=rack[i].color?current.shirt:rack[i];
      if(tile.firstChild && tile.dataset.rendered===item.sku) return;
      tile.replaceChildren();
      tile.dataset.rendered=item.sku;
      const art=current.thumbnail(i);
      if(!item.color) { tile.append(art); return; }
      const shirt=document.createElement('span');
      shirt.className='garment';
      shirt.innerHTML=shirtFor(item.color);
      const print=document.createElement('canvas');
      print.width=print.height=128;
      print.getContext('2d').drawImage(art,0,0,128,128);
      positionPrint(print,current.patch);
      shirt.append(print);
      tile.append(shirt);
    });
    controls();
  }
  function positionPrint(frame,patch) {
    const percent = n => n/proof.size*100+'%';
    Object.assign(frame.style,{
      position:'absolute',left:percent(proof.left+patch.left/10),top:percent(proof.top+patch.top/10),
      width:percent(patch.width/10),height:percent(patch.height/10),
    });
  }
  function preview(index,shirt) {
    if(catalog) sound('open');
    catalog=false;
    if(current.index!==index) size=null;
    current.select(index,shirt);
    const { patch, item, sample } = current;
    const frame=sample || current.canvas;
    image.classList.toggle('gear',!!sample);
    const garment=image.querySelector('.garment');
    garment.innerHTML=localOnly||sample?'':shirtFor(item.color);
    dialog.setAttribute('aria-label',localOnly?'Your raX gib pic':item.name+(sample?'':' Gib T')+', '+cost());
    if(!localOnly) dialog.setAttribute('aria-describedby','gib-terms');
    if(!localOnly) get('#gib-terms').textContent=orderable(item)?
      (sample?item.size+'. '+item.detail+'. ':'Your gib pic on a Bella + Canvas 3001. ')+
      'Printed by Printful. US shipping included. Tax extra.':'Preview only.';
    frame.className = 'frame';
    frame.setAttribute('aria-label',sample?item.name+' preview':'Your raX gib pic');
    positionPrint(frame,patch);
    garment.append(frame);
    if(sample) {
      Object.assign(frame.style,{width:'96%',height:'96%',top:'2%',left:'2%',objectFit:'contain'});
      image.setAttribute('aria-label','Enlarge '+item.name);
    }
    if(localOnly) {
      zoomed=true;
      image.classList.add('zoom');
      image.setAttribute('aria-pressed','true');
      image.setAttribute('aria-label','Close gib pic');
    }
    controls();
    focus(localOnly?back:sample||size?buy:buttons[sizes.indexOf('M')]);
  }
  function open(index) {
    if(!current || offer.hidden || dialog.open) return;
    sound('open');
    for(const product of displays) product.hidden=true;
    relock=document.pointerLockElement===canvas;
    release();
    stick=menuStick();
    offer.hidden=true;
    fromCatalog=!localOnly && (index===undefined || index===items.length);
    // A modal in the first seat would make the other seats' frames inert.
    if(consoleMode || document.documentElement.classList.contains('rax-split')) dialog.show();
    else dialog.showModal();
    if(relock) document.exitPointerLock();
    if(fromCatalog) showCatalog(index===items.length ? pop : undefined);
    else preview(index??0);
  }
  function inspect() {
    if(localOnly || !current || dialog.open || offer.hidden) return false;
    let closest, depth=Infinity;
    current.hits.forEach((hit,i)=>{
      if(hit && hit.left<=0 && hit.right>=0 && hit.bottom<=0 && hit.top>=0 && hit.depth<depth) {
        closest=i;
        depth=hit.depth;
      }
    });
    if(closest===undefined) return false;
    open(closest);
    return true;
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
    image.setAttribute('aria-label','Enlarge gib pic');
    image.querySelector('canvas')?.remove();
    current.sample=null;
    if(restore && fromCatalog && !catalog) {
      sound('back');
      showCatalog();
      return;
    }
    dialog.close();
    catalog=fromCatalog=false;
    if(restore) {
      sound('back');
      offer.hidden=!current;
      canvas.focus({preventScroll:true});
      if(relock) resume();
    }
    relock=false;
    drawn=null;
  }
  const backOne=()=>zoomed&&!localOnly?zoom(false):close();
  image.onclick=()=>localOnly?close():zoom(!zoomed);
  offer.onclick=()=>open();
  back.onclick=backOne;
  dialog.oncancel=e=>{e.preventDefault();backOne();};

  // Rasterize once per URL, outside the game mesh. CSS scales this small
  // bitmap to an integer number of screen dots per module.
  function makeLink(url,until) {
    const cells=qrcode(url,{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
    const bitmap=document.createElement('canvas');
    bitmap.width=bitmap.height=cells.length+8;
    bitmap.style.cssText='display:block;width:100%;height:100%;image-rendering:pixelated';
    const ctx=bitmap.getContext('2d');
    ctx.fillStyle='white';
    ctx.fillRect(0,0,bitmap.width,bitmap.height);
    ctx.fillStyle='black';
    cells.forEach((row,y)=>row.forEach((dark,x)=>{if(dark) ctx.fillRect(x+4,y+4,1,1);}));
    return {url,until,bitmap,cells};
  }
  function showLink(link) {
    const sale=orderable(current.item);
    if(!mobile) {
      cells=link.cells;
      code.replaceChildren(link.bitmap);
      code.hidden=false;
      const caption=(sale?'Scan to buy ':'Scan to preview ')+current.item.name+(gear()?', '+current.item.size:' Gib T, '+size)+' for '+cost();
      code.setAttribute('aria-label',caption);
      message.textContent=caption;
    }
    if(!tv) {
      pay.href=link.url;
      pay.textContent=sale?'Open Stripe':'Preview';
      pay.target=mobile && window.self===window.top?'_self':'_blank';
      pay.hidden=false;
    }
    expiry=setTimeout(()=>{
      resetLink();
      message.textContent='Link expired. Retry.';
      controls();
      focus(buy);
    },Math.max(0,link.until-Date.now()));
    controls();
    focus(tv?back:pay);
    sound('ready');
    // In embedded games leave the link available if the popup is blocked.
    if(sale && !tv) pay.click();
  }

  async function checkout() {
    if(!current||localOnly||pending||!dialog.open||zoomed||buy.hidden||buy.disabled) return;
    const frame=current, preview=!orderable(frame.item), sku=frame.item.sku;
    const choice=preview?null:gear()?oneSize:size;
    if(preview && mobile) return zoom(true);
    const key=sku+'/'+(choice || 'preview');
    const cached=links.get(key);
    if(cached && cached.until>Date.now()+5000 && !!cached.cells===!mobile) return showLink(cached);
    sound('checkout');
    const started=Date.now();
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
          if (!send({type:'gib-t',life:frame.life,color:sku})) {
            if (++attempts < 6) setTimeout(ask,200);
            else { failure='Game offline. Retry.'; resolve(null); }
          }
        };
        let attempts=0;
        ask();
      });
      if(request.denied) failure='Reopen item.';
      if(!ticket || !active()) throw Error();
      failure='Print failed. Retry.';
      const art=frame.sample || frame.canvas;
      const blob=art.png ?? await new Promise(resolve=>art.toBlob(resolve,'image/png'));
      if(!blob || !active()) throw Error();
      art.png=blob; // Reuse the exact approved bytes on a retry.
      failure='Upload failed. Retry.';
      const endpoint=new URL('./gib-t/'+(preview?'phone':'checkout/'+choice),import.meta.url);
      const response=await fetch(endpoint,{
        method:'POST',body:blob,headers:{Authorization:'Bearer '+ticket},
        credentials:'omit',referrerPolicy:'no-referrer',signal:request.signal,
      });
      if (!response.ok) {
        failure=({400:'Invalid print.',403:'Reopen item.',409:'New print needed.',
          413:'Print too large.',502:'Link failed.',503:'Shop offline. Retry.'})[response.status] ||
          'Upload error '+response.status+'.';
        throw Error();
      }
      failure=preview?'Preview failed.':'Checkout failed.';
      const {url,expiresIn}=await response.json();
      if(!active() || typeof url!=='string') throw Error();
      let until=started+599000;
      if(preview) {
        if(!url.startsWith(api+'/choose/') || !/^[\w-]{54}$/.test(url.slice((api+'/choose/').length)) ||
           !Number.isInteger(expiresIn) || expiresIn<=0 || expiresIn>600) throw Error();
        until=started+expiresIn*1000-1000;
      } else if(url!==api+'/pay/'+ticket.split('.')[0]+'/'+choice) throw Error();
      const link=mobile ? {url,until} : makeLink(url,until);
      links.set(key,link);
      showLink(link);
    } catch {
      if(request===pending) {
        sound('error');
        message.textContent=failure;
      }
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
    const columns=hud?.columns || 4;
    const grid=catalog ? [...Array.from({length:Math.ceil(tiles.length/columns)},(_,i)=>tiles.slice(i*columns,(i+1)*columns)),[pop,back]] :
      zoomed ? [[image],[back]] :
      pending || !code.hidden ? (pay.hidden ? [[back]] : [[pay],[back]]) :
      [[image],...(gear()?[]:[colors,...rows]),...(buy.disabled?[]:[[pay.hidden?buy:pay]]),[back]];
    const next=menuStep(grid,document.activeElement,direction,column);
    if(next!==document.activeElement) sound('move',Math.max(0,(catalog?catalogButtons:buttons).indexOf(next)));
    focus(next);
  }
  function activate() {
    const node=document.activeElement;
    if(dialog.contains(node) && node.matches('button:not(:disabled),a[href]') && !node.closest('[hidden]')) node.click();
  }
  function jumpItem(step) {
    const index=tiles.indexOf(document.activeElement);
    const next=((index<0 && step<0 ? 0 : index)+step+tiles.length)%tiles.length;
    sound('move',next);
    focus(tiles[next]);
  }
  return {
    inspect,
    get open(){return dialog.open;},
    get label(){
      if(!current) return '';
      if(localOnly) return dialog.open?'Gib pic. B or Escape closes.':'Gib Room. View your print with X, F, E or a tap.';
      if(cells) return message.textContent;
      return dialog.open?'Gib shop. Move with the D-pad, left stick or arrows. A, R3 or Enter selects. B or Escape goes back.':
        'Gib Room. Tap an item or open the full shop with X, F or E.';
    },
    ticket(data) {
      if(pending && current?.life===data.life && current.item.sku===(data.color ?? 'black')) {
        if (!data.ticket) pending.denied=true;
        pending.resolve(data.ticket);
      }
    },
    show(frame, layout) {
      if (!current && !frame) return;
      if (frame !== current) {
        close(false);
        links.clear();
        current = frame;
        size=null;
        resetLink();
        hud = drawn = null;
        ink.hidden = true;
        if (ink.width) ink.width = 0;
        offer.hidden = !frame;
        for(const tile of tiles) tile.replaceChildren();
        for(const product of displays) product.hidden=true;
        mobile=!!frame && !!handheld();
      }
      if (!current) return;
      if (!localOnly && (bops!==layout.bops || ownsPop!==layout.pop)) {
        if (catalog && layout.pop && !ownsPop) {
          sound('ready');
          message.textContent='Pop equipped. '+layout.bops+' bops left.';
        }
        bops=layout.bops;
        ownsPop=layout.pop;
        confirmPop=false;
        popLabel();
      }
      const {W,H,safeX,safeY,pixelScale,pointerBox,tvMode,input,padLayout} = layout;
      consoleMode = layout.consoleMode;
      // A console uses phone checkout even when a mouse wakes it. A browser
      // with an idle pad can still follow a deliberate tap to Stripe.
      const device = consoleMode ? 'pad' : input;
      if (!dialog.open) {
        if(consoleMode) mobile=false;
        tv = consoleMode || (!mobile && tvMode && device==='pad');
        // Clip the projected samples to this seat. The nearest item gets
        // the tap where two bounds overlap, even after turning around.
        for(const [i,product] of displays.entries()) {
          const hit=current.hits[i];
          if(!hit) { product.hidden=true; continue; }
          const x=Math.max(0,(1+hit.left)*W/2), y=Math.max(0,(1-hit.top)*H/2);
          const w=Math.min(W,(1+hit.right)*W/2)-x, h=Math.min(H,(1-hit.bottom)*H/2)-y;
          product.hidden=w<=0 || h<=0;
          if(!product.hidden) {
            place(product,{x,y,w,h},pixelScale,pointerBox.left,pointerBox.top);
            product.style.zIndex=String(Math.round(1000-100*hit.depth));
          }
        }
      }
      const openingCatalog=catalog && tiles[0].hidden;
      const active=openingCatalog ? catalogStart : document.activeElement;
      const focusIndex = (catalog?tiles:buttons).indexOf(active);
      const colorFocus=colors.indexOf(active);
      const focusName = active?.className;
      const key = [W,H,safeX,safeY,pixelScale,devicePixelRatio,pointerBox.left,pointerBox.top,device,padLayout,tv,
        dialog.open,size,zoomed,focusIndex,colorFocus,focusName,!!pending,message.textContent,buy.hidden,pay.hidden].join('|');
      if (drawn === key) return hud;
      const {left,top} = pointerBox;
      const grid = gibGrid(layout,dialog.open,!!cells,devicePixelRatio,catalog);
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
        {tv, localOnly, catalog, pop:ownsPop, confirmPop, bops, item:current.item, input:device, price:cost(), sizes, size, cells, enlarged:zoomed, open:dialog.open, focusIndex, focusName,
          colorFocus, pending:!!pending, actionLabel:buy.textContent, message:message.textContent, pay:!pay.hidden,payLabel:pay.textContent},paint);
      if (paint) for (const dim of ['x','y','w','h']) hud.region[dim] *= scale/pixelScale;
      const {targets,unit} = hud;
      const element = dialog.open ? dialog : offer;
      element.style.setProperty('--gib-dot',unit*scale+'px');
      if (dialog.open) {
        place(dialog,{x:0,y:0,w:W,h:H},pixelScale,left,top);
        place(back,targets.close,scale);
        if(targets.items) {
          tiles.forEach((tile,i)=>{
            place(tile,targets.items[i],scale);
            tile.hidden=false;
          });
          place(pop,targets.pop,scale);
          pop.hidden=false;
          if(openingCatalog) focus(active);
        }
        if (targets.proof) place(image,targets.proof,scale);
        if (targets.colors) colors.forEach((b,i)=>place(b,targets.colors[i],scale));
        if (targets.sizes) buttons.forEach((b,i)=>place(b,targets.sizes[i],scale));
        if (targets.action) place(buy.hidden ? pay : buy,targets.action,scale);
        if (targets.qr) {
          place(code,targets.qr,scale);
          code.hidden = false;
        }
      } else {
        place(offer,targets.offer,scale,left,top);
      }
      drawn = key;
      return hud;
    },
    key(e) {
      if((e.target===offer || displays.includes(e.target)) && ['Enter','NumpadEnter','Space'].includes(e.code)) {
        e.stopPropagation();
        return true;
      }
      if(!dialog.open) {
        if(offer.hidden || e.metaKey || e.ctrlKey || e.altKey) return false;
        if(['KeyF','KeyE'].includes(e.code)) {
          if(!e.repeat) open();
        } else return false;
      } else {
        if(e.code==='BracketLeft' || e.code==='BracketRight') return false;
        if(e.code==='Tab' || e.metaKey || e.ctrlKey || e.altKey) {e.stopPropagation();return true;}
        if(catalog && (e.code==='PageUp' || e.code==='PageDown')) {
          if(!e.repeat) jumpItem(e.code==='PageUp'?-1:1);
        } else if(e.code.startsWith('Arrow')) move(e.code.slice(5));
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
        if(input.use && inspect()) return true;
        if(!input.prompt) return false;
        useControls('pad');
        open();
      } else if(input.cancel) {
        releasing=true;
        backOne();
      } else if(input.prompt && catalog) activate();
      else if(input.zoomClick || input.prompt) zoom(!zoomed);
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
