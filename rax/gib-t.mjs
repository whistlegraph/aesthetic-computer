import { gibT, proof, shirt } from './gib-t-product.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { gibHud, gibGrid } from './midlife-view.mjs';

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
// until the player chooses a size and explicitly starts checkout.
export function createGibShop({ canvas, send, release, resume, useControls }) {
  const offer = document.createElement('button');
  offer.id = 'gib-offer';
  offer.hidden = true;
  offer.setAttribute('aria-haspopup','dialog');
  offer.setAttribute('aria-label','Buy Gib T, '+price);
  offer.setAttribute('aria-description','Preview your death frame on a shirt and choose a size.');
  const dialog = document.createElement('dialog');
  dialog.id = 'gib-shop';
  dialog.setAttribute('aria-labelledby','gib-name');
  dialog.setAttribute('aria-describedby','gib-description');
  dialog.innerHTML = `
    <button class="close" aria-label="Back to swimming">×</button>
    <button class="proof" aria-label="Enlarge death frame" aria-pressed="false">
      <span class="garment">${shirt}</span>
    </button>
    <h1 id="gib-name" class="visually-hidden">Gib T</h1>
    <p id="gib-description" class="visually-hidden">Your death frame on a black Bella + Canvas 3001.
      Printed by Printful. US shipping included, tax extra.</p>
    <div class="sizes" role="group" aria-label="Unisex shirt size"></div>
    <div class="pad-guide visually-hidden" hidden></div>
    <button class="buy" disabled>Checkout · ${price}</button>
    <a class="pay" target="_blank" rel="noopener noreferrer" hidden>Open Stripe</a>
    <div class="message visually-hidden" role="status"></div>
    <div class="qr" hidden role="img" aria-label="Scan to open this Stripe checkout on a phone"></div>`;
  const ink = document.createElement('canvas');
  ink.id = 'gib-ink';
  ink.hidden = true;
  ink.setAttribute('aria-hidden','true');
  document.body.append(ink,offer,dialog);
  for (const element of [offer,dialog]) {
    element.addEventListener('pointerdown', e => useControls(e.pointerType === 'mouse' ? 'mouse' : 'touch'));
  }
  const get = sel => dialog.querySelector(sel);
  const image = get('.proof'), buy = get('.buy'), pay = get('.pay'), code = get('.qr');
  const message = get('.message'), choices = get('.sizes');
  let closingWithB = false, enlarged = false;
  let current = null, size = null, tv = false, consoleMode = false, pending = null, relock = false;
  let cells = null, hud, drawn;
  const closeButton = get('.close'), guide = get('.pad-guide');
  const buttons = sizes.map(value=>{
    const button = document.createElement('button');
    button.textContent = value;
    button.onclick = () => choose(value);
    choices.append(button);
    return button;
  });
  function zoom(on) {
    enlarged = on;
    image.classList.toggle('zoom',on);
    image.setAttribute('aria-pressed', String(on));
    image.setAttribute('aria-label',on ? 'See shirt' : 'Enlarge death frame');
  }
  image.onclick = () => zoom(!enlarged);
  function back() {
    if (enlarged) zoom(false);
    else close();
  }
  function choose(value) {
    if (pending) return;
    size = value;
    // Arrow keys move within the group. Tab goes straight to Checkout.
    buttons.forEach(b=>{
      b.setAttribute('aria-pressed', String(b.textContent === size));
      b.tabIndex = b.textContent === (size || 'M') ? 0 : -1;
    });
    busy(false);
    cells = null;
    choices.hidden = false;
    guide.textContent = '← → Size · X Zoom · A '+(value ? 'Checkout' : 'Select')+' · B Back';
    buy.hidden = false;
    pay.hidden = code.hidden = true;
    image.hidden = false;
    message.textContent = '';
    pay.removeAttribute('href');
  }
  function open() {
    if (!current || offer.hidden || dialog.open) return;
    release();
    relock = document.pointerLockElement === canvas;
    const { canvas:frame, patch } = current;
    frame.className = 'frame';
    frame.setAttribute('aria-label','Your Rax death frame');
    const percent = n => n/proof.size*100+'%';
    Object.assign(frame.style,{
      left:percent(proof.left+patch.left/10), top:percent(proof.top+patch.top/10),
      width:percent(patch.width/10), height:percent(patch.height/10),
    });
    get('.garment').append(frame);
    // A modal in the first seat would make the other seats' frames inert.
    if (consoleMode || document.documentElement.classList.contains('rax-split')) dialog.show();
    else dialog.showModal();
    offer.hidden = true;
    if (relock) document.exitPointerLock();
    buttons[sizes.indexOf(size || 'M')].focus({preventScroll:true});
  }
  function close(back = true) {
    if (!dialog.open) return;
    const request = pending;
    pending = null;
    request?.abort();
    zoom(false);
    dialog.close();
    drawn = null;
    if (buy.hidden || request) choose(size);
    image.querySelector('canvas')?.remove();
    if (back) {
      offer.hidden = !current;
      canvas.focus({preventScroll:true});
      if (relock) resume();
    }
    relock = false;
  }
  closeButton.onclick = () => close();
  dialog.oncancel = e => { e.preventDefault(); back(); };
  offer.onclick = open;
  function busy(on) {
    buy.disabled = on || !size;
    buy.textContent = on ? 'Preparing…' : (size ? 'Checkout' : 'Choose size')+' · '+price;
    buttons.forEach(b=>b.disabled=on);
  }
  async function checkout(pad = false) {
    if (!size || pending || !current || !dialog.open || buy.hidden) return;
    const request = pending = new AbortController();
    const timeout = setTimeout(()=>request.abort(),25000);
    let tab;
    // Embedded browsers can reject new windows. Keep the phone handoff usable.
    const scan = tv || pad;
    if (!scan) try { tab = window.open('about:blank','_blank'); } catch {}
    try {
      if (tab) {
        tab.opener = null;
        tab.document.title = 'Gib T · Rax';
        tab.document.body.textContent = 'Preparing your Gib T…';
      }
      busy(true);
      message.textContent = '';
      const ticket = await new Promise(resolve=>{
        request.resolve = resolve;
        request.signal.addEventListener('abort',()=>resolve(null),{ once:true });
        if (!send({ type:'gib-t', life:current.life })) resolve(null);
      });
      if (!ticket || pending !== request) throw Error();
      const blob = await new Promise(resolve=>current.canvas.toBlob(resolve,'image/png'));
      if (!blob) throw Error();
      const response = await fetch(api+'/'+size,{
        method:'POST', body:blob, headers:{ Authorization:'Bearer '+ticket },
        credentials:'omit', referrerPolicy:'no-referrer', signal:request.signal,
      });
      const result = await response.json();
      if (!response.ok || !result.url?.startsWith(api+'/pay/')) {
        if (request === pending && response.status === 409) message.textContent = 'Checkout closed for this size.';
        throw Error();
      }
      if (request !== pending || request.signal.aborted) { tab?.close(); return; }
      guide.textContent = 'B Back';
      pay.href = result.url;
      buy.hidden = true;
      pay.hidden = scan;
      if (!tab || tab.closed) {
        cells = qrcode(result.url,{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
        zoom(false);
        choices.hidden = image.hidden = true;
        message.textContent = 'Scan to pay on your phone. Size '+size+', '+price+'.';
      }
      (scan ? closeButton : pay).focus({preventScroll:true});
      if (tab && !tab.closed) tab.location.replace(result.url);
    } catch {
      if (tab && !tab.closed) tab.close();
      if (request === pending && !message.textContent) message.textContent = 'Checkout unavailable. Try again.';
    } finally {
      clearTimeout(timeout);
      if (request === pending) pending = null;
      busy(!!pending);
    }
  }
  buy.onclick = () => checkout();
  function step(direction) {
    const i = buttons.indexOf(document.activeElement);
    const start = i < 0 ? sizes.indexOf(size || 'M') : i;
    const next = (start+sizes.length+direction)%sizes.length;
    choose(sizes[next]);
    buttons[next].focus();
  }
  return {
    get open() { return dialog.open; },
    ticket(data) {
      if (pending && current?.life === data.life) pending.resolve(data.ticket);
    },
    show(frame, layout) {
      if (!current && !frame) return;
      if (frame !== current) {
        close(false);
        current = frame;
        choose(null);
        hud = drawn = null;
        ink.hidden = true;
        if (ink.width) ink.width = 0;
        offer.hidden = !frame;
      }
      if (!current) return;
      const {W,H,safeX,safeY,pixelScale,pointerBox,tvMode,input,padLayout} = layout;
      consoleMode = layout.consoleMode;
      // A console uses phone checkout even when a mouse wakes it. A browser
      // with an idle pad can still follow a deliberate tap to Stripe.
      const device = consoleMode ? 'pad' : input;
      tv = consoleMode || (tvMode && device === 'pad');
      const scan = cells && pay.hidden;
      const key = [W,H,safeX,safeY,pixelScale,devicePixelRatio,pointerBox.left,pointerBox.top,device,padLayout,tv,
        dialog.open,size,enlarged,!!pending,message.textContent,buy.hidden,pay.hidden].join('|');
      if (drawn === key) return hud;
      guide.hidden = device !== 'pad';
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
        {tv:cells ? scan : tv, input:device, price, sizes, size, cells, enlarged, open:dialog.open,
          pending:!!pending, message:message.textContent, pay:!pay.hidden},paint);
      if (paint) for (const dim of ['x','y','w','h']) hud.region[dim] *= scale/pixelScale;
      const {targets,unit} = hud;
      const element = dialog.open ? dialog : offer;
      element.style.setProperty('--gib-dot',unit*scale+'px');
      if (dialog.open) {
        place(dialog,{x:0,y:0,w:W,h:H},pixelScale,left,top);
        place(closeButton,targets.close,scale);
        if (targets.proof) place(image,targets.proof,scale);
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
      // Let the focused button handle Enter and Space without moving the
      // swimmer or opening the prompt. Keep Rax's density shortcuts live.
      if (e.target === offer && ['Enter','NumpadEnter','Space'].includes(e.code)) {
        e.stopPropagation();
        return true;
      }
      if (dialog.open) {
        if (e.code === 'BracketLeft' || e.code === 'BracketRight') return false;
        if (e.code === 'Escape') {
          back();
        } else if (e.code === 'ArrowLeft' || e.code === 'ArrowRight') {
          useControls('mouse');
          if (!pending && !cells) step(e.code === 'ArrowLeft' ? -1 : 1);
        } else {
          // Keep native button activation and Tab inside the dialog.
          e.stopPropagation();
          return true;
        }
      } else if (!offer.hidden && (e.code === 'KeyF' || e.code === 'KeyE') && !e.metaKey && !e.ctrlKey && !e.altKey) {
        if (!e.repeat) { useControls('mouse'); open(); }
      } else return false;
      e.preventDefault();
      e.stopImmediatePropagation();
      return true;
    },
    pad(input) {
      // B also dives. Consume the whole press that returned to swimming.
      if (closingWithB && input.backHeld) return true;
      closingWithB = false;
      if (!dialog.open) {
        if (offer.hidden || !input.prompt) return false;
        open();
      } else if (input.cancel) {
        closingWithB = true;
        back();
      } else if (!pending && !cells) {
        if (input.prompt) zoom(!enlarged);
        else if (input.dleft || input.dright) step(input.dleft ? -1 : 1);
        else if (input.select) {
          if (size && !buy.hidden) void checkout(true);
          else if (!size) choose(buttons.includes(document.activeElement) ? document.activeElement.textContent : 'M');
        }
      }
      return true;
    },
  };
}
