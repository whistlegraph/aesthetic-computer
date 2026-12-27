import { orderable, oneSize, rack, shirtColors, shopName, TEE_COST } from './gib-t-product.mjs';
import { markOf } from './gib-kind.mjs';
import { exhibits, handleColors, pop, sunglasses } from './gib-showroom.mjs';
import { handleMonthlyUSD, sizes, price, sampleRect, tagPosition, tagLayout, paintTag, paintHint } from './gib-tag.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { POP_COST } from './pop.mjs';
import { lenses, SUNGLASSES_COST } from './sunglasses.mjs';
import { menuStep } from './menu-controls.mjs';

const api='https://aesthetic.computer/api/gib-t';

// The existing verified monthly checkout signs in on the device that pays.
// Neither a Rax credential nor a picture belongs in this handoff.
export function supportLink() {
  const url=new URL('https://aesthetic.computer/support.html');
  url.search=new URLSearchParams({source:'handle-colors',amount:handleMonthlyUSD,currency:'usd',checkout:'1'});
  return url.href;
}

function makeLink(url,until) {
  const cells=qrcode(url,{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
  const bitmap=document.createElement('canvas');
  bitmap.width=bitmap.height=cells.length+8;
  const ctx=bitmap.getContext('2d');
  ctx.fillStyle='white';
  ctx.fillRect(0,0,bitmap.width,bitmap.height);
  ctx.fillStyle='black';
  cells.forEach((row,y)=>row.forEach((dark,x)=>{if(dark) ctx.fillRect(x+4,y+4,1,1);}));
  return {url,until,bitmap};
}

function place(node,{x,y,w,h},scale=1,left=0,top=0) {
  Object.assign(node.style,{left:left+x*scale+'px',top:top+y*scale+'px',width:w*scale+'px',height:h*scale+'px'});
}

const focus=node=>node?.focus({preventScroll:true});

// The same perspective bounds drive the pointer and the controller. A small
// allowance lets the player aim at the stand just below a small sample.
export function aimedItem(hits) {
  let best,depth=Infinity;
  hits.forEach((hit,i)=>{
    if(!hit || hit.depth>=depth || hit.left>.04 || hit.right<-.04 || hit.bottom>.08 || hit.top<-.08) return;
    best=i;
    depth=hit.depth;
  });
  return best;
}

export function createGibShop({ canvas, send, release, resume, useControls, join, localOnly=false, handheld=()=>false, sound=()=>{} }) {
  const layer=document.createElement('div');
  layer.className='gib-displays';
  const tag=document.createElement('section');
  tag.id='gib-item';
  tag.hidden=true;
  tag.setAttribute('role','group');
  tag.innerHTML=`
    <canvas class="ink" aria-hidden="true"></canvas>
    <p class="visually-hidden terms"></p>
    <div class="message visually-hidden" role="status" aria-live="polite"></div>`;
  const ink=tag.querySelector('.ink'), terms=tag.querySelector('.terms'), message=tag.querySelector('.message');
  const items=localOnly?exhibits.filter(e=>e.item===rack[0]):exhibits;
  const film=document.createElement('button');
  film.id='gib-replay';
  film.hidden=true;
  film.setAttribute('aria-label','Watch your slow-motion replay');
  film.setAttribute('aria-expanded','false');
  film.onclick=()=>watching ? closeFilm() : watch();
  layer.append(film);
  const displays=items.map(({item,index})=>{
    const node=document.createElement('button');
    node.className='gib-wall';
    node.dataset.sku=item.sku;
    node.setAttribute('aria-controls',tag.id);
    node.setAttribute('aria-expanded','false');
    node.setAttribute('aria-label',localOnly?'View gib pic':item===handleColors?'Custom handle colors, $'+handleMonthlyUSD+' per month':
      shopName(item)+', '+price(item));
    node.hidden=true;
    node.onclick=()=>open(index);
    const hint=document.createElement('canvas');
    hint.setAttribute('aria-hidden','true');
    node.append(hint);
    layer.append(node);
    return node;
  });
  for(const node of [layer,tag])
    node.addEventListener('pointerdown',e=>useControls(e.pointerType));
  document.body.append(layer,tag);

  let current,layout,active=-1,aimed,selected,signature,art,size;
  let tv=false,mobile=false,landscape=false,relock=false,releasing=false,column=2;
  let bops=0,confirm=false,watching=false,lens=lenses[0];
  let proof=false,link,pending,expiry,card,drawn,restoreFocus;
  const links=new Map(), controls=new Map();
  const button=(id,action,label=id)=>{
    const node=document.createElement('button');
    node.className=id;
    node.textContent=label;
    node.setAttribute('aria-label',label);
    node.onclick=action;
    controls.set(id,node);
    return node;
  };
  const back=button('close',backOne,'Close');
  const image=button('image',backOne,'Back to item');
  if(!localOnly) {
    const group=(label,ids,action,names=ids)=>{
      const row=document.createElement('div');
      row.setAttribute('role','group');
      row.setAttribute('aria-label',label);
      ids.forEach((id,i)=>row.append(button(id,()=>action(i),names[i])));
      tag.append(row);
    };
    group('Shirt color',shirtColors.map(s=>s.color),i=>{
      if(!selected?.color || selected.tee || pending || link || proof) return;
      current.chooseShirt(shirtColors[i]);
      selected=current.shirt;
      change(selected.color);
    },shirtColors.map(s=>s.name));
    group('Unisex shirt size',sizes,i=>{
      if(!selected?.color || pending || link || proof) return;
      size=sizes[i];
      change(primary());
    });
    group('Sunglasses lens',lenses.map(l=>l.name),i=>{
      if(selected!==sunglasses) return;
      confirm=false;
      lens=lenses[i];
      change(lens.name);
    });
    const pay=document.createElement('a');
    pay.className='pay';
    pay.rel='noopener noreferrer';
    controls.set('pay',pay);
    const qr=document.createElement('div');
    qr.className='qr';
    qr.setAttribute('role','img');
    controls.set('qr',qr);
    tag.append(button('proof',zoom,'Print'),button('buy',()=>checkout(false),'Checkout'),
      button('scan',()=>checkout(true),'Get QR'),button('pop',getItem,'Get Pop'),
      button('sunglasses',getItem,'Get sunglasses'),button('wear',getItem,'Wear tee'),
      button('back',backOne,'Back'),pay,qr);
  }
  tag.append(image,back);
  const idOf=node=>node?.className;
  const primary=()=>tv?'scan':'buy';
  const preview=()=>!current?.printable && !selected.tee && orderable(selected);
  // What each bops thing costs, who has it, and the button that gets it.
  const inBops=item=>item===pop || item===sunglasses || !!item?.wear;
  const costOf=item=>item===sunglasses?SUNGLASSES_COST:item===pop?POP_COST:TEE_COST;
  const has=(item,view=layout)=>item===sunglasses?!!view?.sunglasses:!!item?.wear && !!view?.tees?.includes(item.wear);
  const getter=()=>selected.wear?'wear':selected.sku;
  const start=()=>selected.wear?'wear':preview()?(selected.color||'close'):localOnly?'image':selected===pop?'pop':selected===sunglasses?lens.name:
    selected.color&&!size?'M':primary();
  const fullPrint=()=>art??=current.proof(selected);
  function change(id) {
    sound('size');
    message.textContent='';
    update(id);
  }
  function getItem() {
    if(!inBops(selected) || (selected===pop && layout.pop)) return;
    if(layout.trial) {
      close(false);
      relock=false;
      join();
      return;
    }
    const shades=selected===sunglasses, owned=has(selected);
    if(!owned && bops<costOf(selected)) return;
    if(!owned && !confirm) {
      sound('open');
      confirm=true;
    } else {
      confirm=false;
      const command=shades ? {type:owned?'wear-sunglasses':'buy-sunglasses',
        lens:layout.sunglasses===lens.name?'off':lens.name} :
        selected.wear ? {type:owned?'wear-tee':'buy-tee',tee:layout.tee===selected.wear?'off':selected.wear} : {type:'buy-pop'};
      if(!send({...command,life:current.life})) message.textContent='Game offline. Retry.';
    }
    update(getter());
  }
  tag.addEventListener('focusin',e=>{
    if(confirm && e.target!==controls.get(getter())) { confirm=false; update(); }
  });

  function state() {
    const needsSize=selected.color && !size;
    const sub=selected===handleColors;
    const owned=has(selected), cost=costOf(selected);
    const short=cost-bops;
    const offer=layout.trial?'Get a handle':short>0?'Need '+short+' more bop'+(short===1?'':'s'):null;
    const labels={
      buy:needsSize?'Pick size':sub?'Subscribe':'Checkout',
      scan:'Get QR', proof:'Print', pay:sub?'Open AC':'Open Stripe', back:'Back',
      pop:offer || (confirm?'Confirm Pop':'Get Pop'),
      sunglasses:owned ? (layout.sunglasses===lens.name?'Take off':'Wear '+lens.name) :
        offer || (confirm?'Confirm '+lens.name:'Get '+lens.name),
      wear:owned ? (layout.tee===selected.wear?'Take off':'Wear it') : offer || (confirm?'Confirm tee':'Get and wear'),
    };
    const disabled=new Set();
    if(pending || needsSize) { disabled.add('buy'); disabled.add('scan'); }
    if(inBops(selected) && !layout.trial && !owned && bops<cost) disabled.add(getter());
    return {item:selected,handle:selected.tee?null:signature,size,tv,touch:mobile,landscape,localOnly,preview:preview(),proof,qr:link?.bitmap.width,
      bops,lens,owned,trial:layout.trial,labels,disabled,focus:idOf(document.activeElement),
      message:preview()?'Enter via bowl to print':message.textContent};
  }

  function update(focusId) {
    const s=state();
    card=tagLayout(s);
    const title=selected===handleColors?'Custom handle colors':selected.color && !selected.tee?selected.name+' Gib T':shopName(selected);
    tag.dataset.sku=selected.sku;
    tag.setAttribute('aria-label',localOnly?'Your raX gib pic':title+', '+price(selected,s.owned)+
      (selected===sunglasses?', '+lens.name+' selected, all five colors included':'')+
      (signature && !selected.tee?', '+signature.text:''));
    terms.textContent=s.preview?'Enter through the Gib Shop ring in the bowl to print your fall.':localOnly?'':selected.wear?'Virtual. Worn in raX, nothing ships. '+(s.owned?'You own it.':bops+' bops in bank.'):s.owned?
      'Type /shades in the bowl to change lenses.':selected===pop || selected===sunglasses?bops+' bops in bank.':selected===handleColors?
      'Monthly AC support. Renews monthly. Cancel anytime.':
      (selected.color?'Bella + Canvas 3001. ':selected.size+'. '+selected.detail+'. ')+
      'Printed by Printful. US shipping included. Tax extra.';
    for(const [id,node] of controls) {
      node.hidden=!card.targets[id];
      if(node.parentElement!==tag) node.parentElement.hidden=node.hidden;
      if(node.hidden) continue;
      if(s.labels[id]) {
        node.textContent=s.labels[id];
        node.setAttribute('aria-label',s.labels[id]);
      }
      if(id==='close') node.setAttribute('aria-label',(proof&&!localOnly)||link?'Back to item':'Close');
      if(id==='image') node.setAttribute('aria-label',localOnly?'Close gib pic':'Back to item');
      if(id==='proof') node.setAttribute('aria-label','Inspect print');
      if(id==='pop' || ((id==='sunglasses' || id==='wear') && !s.owned))
        node.setAttribute('aria-label',s.trial?'Get a handle to count bops':s.labels[id]+', '+price(selected)+'. You have '+bops+'.');
      if(id==='qr') node.setAttribute('aria-label',(selected===handleColors?'Scan to subscribe, ':'Scan to buy ')+
        title+(selected.color?', '+size:'')+', '+price(selected));
      if(node.tagName==='BUTTON') node.disabled=s.disabled.has(id) || (!!pending && id!=='close');
      if(node.parentElement!==tag) {
        const chosen=selected===sunglasses ? id===lens.name : id===selected.color || id===size;
        node.setAttribute('aria-pressed',String(chosen));
      }
    }
    drawn=null;
    position();
    if(focusId) focus(controls.get(focusId)?.disabled?back:controls.get(focusId));
  }

  function position() {
    const box=sampleRect(current.hits[active],layout);
    if(!box) return close();
    const {pointerBox,pixelScale}=layout;
    const region=tagPosition(layout,box,card,tv,devicePixelRatio);
    const {scale,edge,pin}=region;
    place(tag,region,1,pointerBox.left,pointerBox.top);
    if(tag.dataset.edge!==edge) tag.dataset.edge=edge;
    tag.style.setProperty('--pin',pin+'px');
    tag.style.setProperty('--dot',scale+'px');
    const focusId=idOf(document.activeElement);
    if(!drawn || drawn.focusId!==focusId || drawn.scale!==scale || drawn.dpr!==devicePixelRatio) {
      paintTag(ink,card,state(),scale*devicePixelRatio);
      for(const [id,target] of Object.entries(card.targets)) place(controls.get(id),target,scale);
      drawn={focusId,scale,dpr:devicePixelRatio};
    }
    tag.hidden=false;
    return {region:{id:'gib-item',x:region.x/pixelScale,y:region.y/pixelScale,w:region.w/pixelScale,h:region.h/pixelScale}};
  }
  function open(index) {
    if(!current || displays[index]?.hidden!==false || !current.hits[index]) return;
    if(active===index) return selected && orderable(selected) ? zoom() : close();
    if(active>=0) close(false);
    else {
      relock=document.pointerLockElement===canvas;
      release();
    }
    active=index;
    const item=exhibits[index].item;
    selected=item.color && !item.tee?current.shirt:item;
    if(item===sunglasses) lens=lenses.find(l=>l.name===layout.sunglasses) || lenses[0];
    displays[index].setAttribute('aria-expanded','true');
    column=2;
    sound('open');
    if(localOnly) {
      proof=true;
      image.replaceChildren(fullPrint());
    }
    update(start());
    if(relock && document.pointerLockElement===canvas) document.exitPointerLock();
  }
  function inspect() {
    if(aimed===undefined || active>=0) return false;
    if(aimed===film) return watch();
    open(aimed);
    return active>=0;
  }
  function watch() {
    if(watching || film.hidden || !current?.reel || active>=0) return false;
    relock=document.pointerLockElement===canvas;
    release();
    current.reel.restart();
    watching=true;
    for(const node of displays) node.hidden=true;
    film.style.zIndex='';
    film.classList.remove('aimed');
    film.setAttribute('aria-label','Return to the Gib Room');
    film.setAttribute('aria-expanded','true');
    focus(film);
    sound('open');
    if(relock && document.pointerLockElement===canvas) document.exitPointerLock();
    return true;
  }
  function closeFilm(restore=true) {
    if(!watching) return;
    watching=false;
    film.setAttribute('aria-label','Watch your slow-motion replay');
    film.setAttribute('aria-expanded','false');
    if(restore) {
      sound('back');
      focus(canvas);
      if(relock) resume();
    }
    relock=false;
  }
  function resetLink() {
    clearTimeout(expiry);
    link=null;
    controls.get('qr')?.replaceChildren();
    controls.get('pay')?.removeAttribute('href');
    message.textContent='';
  }
  function close(restore=true,cue='back') {
    if(active<0) return;
    const request=pending;
    pending=null;
    request?.abort();
    resetLink();
    displays[active].setAttribute('aria-expanded','false');
    tag.hidden=true;
    tag.removeAttribute('aria-label');
    delete tag.dataset.sku;
    image.replaceChildren();
    art=selected=card=drawn=null;
    active=-1;
    proof=confirm=false;
    if(restore) {
      sound(cue);
      focus(canvas);
      if(relock) resume();
      relock=false;
    }
  }
  function backOne() {
    if(localOnly || (!link && !proof)) return close();
    sound('back');
    proof=false;
    image.replaceChildren();
    resetLink();
    update(restoreFocus || start());
  }
  function zoom() {
    if(proof) return backOne();
    if(!orderable(selected) || preview() || link || pending) return;
    sound('zoom');
    restoreFocus=tag.contains(document.activeElement)?idOf(document.activeElement):start();
    image.replaceChildren(fullPrint());
    proof=true;
    update('image');
  }
  function showLink(value,scan) {
    message.textContent='';
    restoreFocus=scan?'scan':'buy';
    const pay=controls.get('pay');
    const navigate=mobile && window.self===window.top;
    if(!tv) {
      pay.href=value.url;
      pay.target=navigate?'_self':'_blank';
    }
    if(!scan && navigate) {
      // Leave the item usable if the player comes back with browser Back.
      update('buy');
      pay.click();
      return;
    }
    link=value;
    controls.get('qr').replaceChildren(value.bitmap);
    if(value.until) expiry=setTimeout(()=>{
      resetLink();
      message.textContent='Link expired. Retry.';
      update(primary());
    },Math.max(0,value.until-Date.now()));
    update(tv?'back':'pay');
    sound('ready');
    if(!scan && !tv) pay.click();
  }

  async function checkout(scan) {
    if(!current || active<0 || localOnly || preview() || pending || link || proof || (!scan && tv)) return;
    if(selected===handleColors) return showLink(makeLink(supportLink()),scan);
    if(!orderable(selected) || (selected.color && !size)) return;
    const frame=current,sku=selected.sku,choice=selected.color?size:oneSize;
    const key=sku+'/'+choice;
    const cached=links.get(key);
    if(cached && cached.until>Date.now()+5000) return showLink(cached,scan);
    sound('checkout');
    const started=Date.now();
    const request=pending=new AbortController();
    let failure='Game timed out. Retry.';
    const timeout=setTimeout(()=>request.abort(),30000);
    const live=()=>pending===request && current===frame && !request.signal.aborted;
    message.textContent='Preparing...';
    update('close');
    try {
      const ticket=await new Promise(resolve=>{
        request.resolve=resolve;
        request.signal.addEventListener('abort',()=>resolve(null),{once:true});
        const ask=()=>{
          if(!live()) return;
          if(!send({type:'gib-t',life:frame.life,color:sku})) {
            if(++attempts<6) setTimeout(ask,200);
            else { failure='Game offline. Retry.'; resolve(null); }
          }
        };
        let attempts=0;
        ask();
      });
      if(request.denied) failure='Reopen item.';
      if(!ticket || !live()) throw Error();
      failure='Print failed. Retry.';
      const print=fullPrint();
      const blob=print.png ?? await new Promise(resolve=>print.toBlob(resolve,'image/png'));
      if(!blob || !live()) throw Error();
      print.png=blob;
      failure='Upload failed. Retry.';
      const response=await fetch(new URL('./gib-t/checkout/'+choice,import.meta.url),{
        method:'POST',body:blob,headers:{Authorization:'Bearer '+ticket},
        credentials:'omit',referrerPolicy:'no-referrer',signal:request.signal,
      });
      if(!response.ok) {
        failure=({400:'Invalid print.',403:'Reopen item.',409:'New print needed.',
          413:'Print too large.',502:'Link failed.',503:'Shop offline. Retry.'})[response.status] ||
          'Upload error '+response.status+'.';
        throw Error();
      }
      failure='Checkout failed.';
      const {url}=await response.json();
      if(!live() || url!==api+'/pay/'+ticket.split('.')[0]+'/'+choice) throw Error();
      const value=makeLink(url,started+599000);
      links.set(key,value);
      pending=null;
      showLink(value,scan);
    } catch {
      if(request===pending) {
        sound('error');
        message.textContent=failure;
      }
    } finally {
      clearTimeout(timeout);
      if(request===pending) {
        pending=null;
        update(scan?'scan':'buy');
      }
    }
  }

  function move(direction) {
    const rows=card.rows.map(row=>row.map(id=>controls.get(id)).filter(node=>!node.disabled)).filter(row=>row.length);
    const current=document.activeElement;
    const row=rows.find(r=>r.includes(current));
    if(row?.length>1) column=row.indexOf(current);
    let next;
    if(direction==='Next' || direction==='Previous') {
      const list=rows.flat();
      next=list[(list.indexOf(current)+(direction==='Next'?1:-1)+list.length)%list.length];
    } else next=menuStep(rows,current,direction,column);
    if(next!==current) sound('move',rows.flat().indexOf(next));
    focus(next);
  }
  function activate() {
    const node=document.activeElement;
    if(tag.contains(node) && !node.hidden && node.matches('button:not(:disabled),a[href]')) node.click();
  }
  return {
    inspect,
    get open(){return active>=0 || watching;},
    get watching(){return watching;},
    get label(){
      if(!current) return '';
      if(watching) return 'Slow-motion replay. Tap, B or Escape returns to the Gib Room.';
      if(aimed===film && !this.open) return 'Slow-motion replay. Tap the screen or press F, E, X or RT to watch.';
      if(localOnly) return this.open?'Gib pic. B or Escape closes.':'Gib Room. Aim at a print and press X, F or E, or tap it.';
      if(link) return controls.get('qr').getAttribute('aria-label');
      if(this.open && preview()) return tag.getAttribute('aria-label')+'. '+terms.textContent;
      if(this.open) return tag.getAttribute('aria-label')+'. Arrows or D-pad move. A or Enter selects. B or Escape goes back.';
      return 'Gib Room. Tap a sample or aim at it and press F, E, X or RT.';
    },
    ticket(data) {
      if(pending && current?.life===data.life && selected.sku===(data.color ?? 'black')) {
        if(!data.ticket) pending.denied=true;
        pending.resolve(data.ticket);
      }
    },
    show(frame,view) {
      if(!current && !frame) return;
      if(frame!==current) {
        closeFilm(false);
        film.hidden=true;
        close(false);
        relock=false;
        links.clear();
        current=frame;
        signature=frame?.handle;
        size=null;
        aimed=undefined;
        for(const node of displays) node.hidden=true;
      }
      if(!frame) return;
      if(watching) {
        const {left:x,top:y,width:w,height:h}=view.pointerBox;
        place(film,{x,y,w,h});
        return;
      }
      const changedLens=layout?.sunglasses!==view.sunglasses;
      const changedTee=layout?.tee!==view.tee || String(layout?.tees)!==String(view.tees);
      if(changedLens && !localOnly)
        displays[exhibits.findIndex(e=>e.item===sunglasses)].setAttribute('aria-label',
          shopName(sunglasses)+', '+price(sunglasses,view.sunglasses));
      if(changedTee && !localOnly) for(const {item,index} of items) if(item.wear)
        displays[index].setAttribute('aria-label',shopName(item)+', '+price(item,has(item,view)));
      layout=view;
      if(selected?.wear && changedTee) close(true,'ready');
      if(selected===sunglasses && changedLens) close(true,'ready');
      if(selected===pop && view.pop) close(true,'ready');
      if(bops!==view.bops) {
        bops=view.bops;
        confirm=false;
        if(selected===pop) update('pop');
        if(selected===sunglasses || selected?.wear) update();
      }
      const {pixelScale,pointerBox,consoleMode,input,tvMode}=view;
      if(active<0) {
        mobile=!consoleMode && !!handheld();
        tv=consoleMode || (!mobile && tvMode && input==='pad');
      }
      const hits=frame.hits.map((hit,i)=>!displays[i] || (localOnly && !frame.printable && orderable(items[i].item)) ? null : hit);
      aimed=aimedItem(hits);
      const screen=active<0 && frame.reel && sampleRect(frame.screenHit,view);
      film.hidden=!screen;
      if(screen) {
        if(aimed===undefined && aimedItem([frame.screenHit])===0) aimed=film;
        place(film,screen,1,pointerBox.left,pointerBox.top);
        film.style.zIndex=String(Math.round(1000-100*frame.screenHit.depth));
        film.classList.toggle('aimed',aimed===film);
      }
      const labels=[];
      const scale=pixelScale*(view.unit || 1);
      const snap=x=>Math.round(x*devicePixelRatio)/devicePixelRatio;
      for(const [i,node] of displays.entries()) {
        const box=sampleRect(hits[i],view);
        if(!box) { node.hidden=true; continue; }
        place(node,box,1,pointerBox.left,pointerBox.top);
        node.style.zIndex=String(Math.round(1000-100*hits[i].depth));
        node.classList.toggle('aimed',active<0 && aimed===i);
        node.hidden=false;
        const hint=node.firstElementChild;
        if(active>=0) { hint.hidden=true; continue; }
        const item=items[i].item;
        const action=aimed===i || document.activeElement===node || node.matches(':hover');
        const prefix=!action || input==='touch'?'':tv||input==='pad'?'X  ':'F  ';
        const word=localOnly?'Gib pic':prefix+markOf(item)+' '+(item===handleColors?'Colors':shopName(item))+
          (action?'  '+price(item,has(item,view)):'');
        if(hint.dataset.word!==word) {
          paintHint(hint,word);
          hint.dataset.word=word;
        }
        const w=hint.width*scale,h=hint.height*scale;
        const margin=view.safeX*pixelScale;
        const x=snap(Math.max(margin,Math.min(box.x+(box.w-w)/2,view.W*pixelScale-margin-w)));
        let y=snap(box.y+box.h+3*scale);
        // Project the name plates onto the HUD. Never stack two names
        // over each other or let a plate bleed into a split-screen neighbour.
        const under=()=>labels.find(r=>x<r.x+r.w+scale && x+w+scale>r.x && y<r.y+r.h+scale && y+h+scale>r.y);
        for(let r=under();r;r=under()) y=r.y+r.h+scale;
        if(w>view.W*pixelScale-2*margin || y+h>(view.H-view.safeY)*pixelScale) {
          hint.hidden=true;
          continue;
        }
        labels.push({x,y,w,h});
        place(hint,{x:x-box.x,y:y-box.y,w,h});
        hint.hidden=false;
      }
      if(active>=0 && !hits[active]) close();
      const wide=mobile && view.W*pixelScale>=780 && view.W>view.H;
      if(wide!==landscape) {
        landscape=wide;
        if(selected?.color) update();
      }
      if(signature!==current.handle) {
        // Never reuse a checkout for artwork with different ink.
        signature=current.handle;
        links.clear();
        if(active<0) return;
        if(pending) return close();
        const revised=link && orderable(selected);
        if(revised) resetLink();
        art=null;
        if(proof) image.replaceChildren(fullPrint());
        update(revised?primary():undefined);
      }
      if(active<0) return;
      return position();
    },
    key(e) {
      if(!current || e.metaKey || e.ctrlKey || e.altKey) return false;
      if(watching) {
        if(!e.repeat && ['Escape','Backspace','KeyF','KeyE','Enter','NumpadEnter','Space'].includes(e.code)) closeFilm();
        e.preventDefault();
        e.stopImmediatePropagation();
        return true;
      }
      if((e.target===film || displays.includes(e.target)) && ['Enter','NumpadEnter','Space'].includes(e.code)) {
        e.stopPropagation();
        return true;
      }
      if(active<0) {
        if(!['KeyF','KeyE'].includes(e.code) || aimed===undefined) return false;
        if(!e.repeat) inspect();
      } else if(['KeyW','KeyA','KeyS','KeyD','BracketLeft','BracketRight'].includes(e.code)) {
        return false;
      } else if(e.code==='Tab') move(e.shiftKey?'Previous':'Next');
      else if(e.code.startsWith('Arrow')) move(e.code.slice(5));
      else if(!e.repeat) {
        if(e.code==='Escape' || e.code==='Backspace') backOne();
        else if(['Enter','Space','NumpadEnter'].includes(e.code)) activate();
        else if(e.code==='KeyZ') zoom();
      }
      e.preventDefault();
      e.stopImmediatePropagation();
      return true;
    },
    pad(input) {
      if(releasing && (input.backHeld || input.hold || input.zoomHeld)) return true;
      releasing=false;
      if(watching) {
        if(input.cancel || input.select) { releasing=true; closeFilm(); }
        return true;
      }
      if(active<0) {
        if(!current || !(input.use || input.prompt) || aimed===undefined) return false;
        useControls('pad');
        return inspect();
      }
      if(input.cancel) { releasing=true; backOne(); }
      else if(input.zoomClick || input.prompt) zoom();
      else if(input.select) { activate(); releasing=active<0; }
      else if(input.dleft) move('Left');
      else if(input.dright) move('Right');
      else if(input.dup) move('Up');
      else if(input.ddown) move('Down');
      return true;
    },
  };
}
