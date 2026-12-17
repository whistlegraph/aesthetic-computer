import { gibT, proof, shirt } from './gib-t-product.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';

const api = 'https://aesthetic.computer/api/gib-t';
const sizes = Object.keys(gibT.variants);
const price = '$'+gibT.cents/100;

function qr(canvas, url) {
  const cells = qrcode(url,{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
  canvas.width = canvas.height = cells.length+8;
  const g = canvas.getContext('2d');
  g.fillStyle = '#fff';
  g.fillRect(0,0,canvas.width,canvas.height);
  g.fillStyle = '#061723';
  cells.forEach((row,y)=>row.forEach((on,x)=>{ if (on) g.fillRect(x+4,y+4,1,1); }));
}

// The swimmer can ignore the shop entirely. No image leaves the canvas
// until the player chooses a size and explicitly starts checkout.
export function createGibShop({ canvas, send, release, resume, useControls }) {
  const offer = document.createElement('button');
  offer.id = 'gib-offer';
  offer.hidden = true;
  offer.setAttribute('aria-haspopup','dialog');
  const dialog = document.createElement('dialog');
  dialog.id = 'gib-shop';
  dialog.setAttribute('aria-labelledby','gib-name');
  dialog.innerHTML = `
    <button class="close" aria-label="Back to swimming">×</button>
    <button class="proof" aria-label="Enlarge death frame" aria-pressed="false">
      ${shirt}
    </button>
    <section>
      <h1 id="gib-name">Gib T</h1>
      <p>Your death frame on a black Bella + Canvas 3001.</p>
      <div class="sizes" role="group" aria-label="Unisex shirt size"></div>
      <div class="terms">Printed by Printful<br>US shipping included · tax extra</div>
      <div class="pad-guide" hidden>← → Size · A Select · B Back</div>
      <button class="buy" disabled>Checkout · ${price}</button>
      <a class="pay" target="_blank" rel="noopener noreferrer" hidden>Open Stripe ↗</a>
      <div class="message" role="status"></div>
    </section>
    <canvas class="qr" hidden aria-label="Scan to open this Stripe checkout on a phone"></canvas>`;
  document.body.append(offer,dialog);
  for (const element of [offer,dialog]) {
    element.addEventListener('pointerdown', e => useControls(e.pointerType === 'mouse' ? 'mouse' : 'touch'));
  }
  const get = sel => dialog.querySelector(sel);
  const image = get('.proof'), buy = get('.buy'), pay = get('.pay'), code = get('.qr');
  const message = get('.message'), choices = get('.sizes');
  let closingWithB = false;
  let current = null, size = null, device, pending = null, relock = false;
  const buttons = sizes.map(value=>{
    const button = document.createElement('button');
    button.textContent = value;
    button.onclick = () => choose(value);
    choices.append(button);
    return button;
  });
  function zoom(on) {
    image.classList.toggle('zoom',on);
    image.setAttribute('aria-pressed', String(on));
    image.setAttribute('aria-label',on ? 'See shirt' : 'Enlarge death frame');
  }
  image.onclick = () => zoom(!image.classList.contains('zoom'));
  function choose(value) {
    if (pending) return;
    size = value;
    buttons.forEach(b=>b.setAttribute('aria-pressed', String(b.textContent === size)));
    busy(false);
    get('.pad-guide').textContent = value ? '← → Size · A Checkout · B Back' : '← → Size · A Select · B Back';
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
    image.append(frame);
    dialog.showModal();
    offer.hidden = true;
    if (relock) document.exitPointerLock();
    buttons[Math.max(0,sizes.indexOf(size || 'M'))].focus({preventScroll:true});
  }
  function close(back = true) {
    if (!dialog.open) return;
    const request = pending;
    pending = null;
    request?.abort();
    zoom(false);
    dialog.close();
    image.querySelector('canvas')?.remove();
    if (back) {
      offer.hidden = !current;
      canvas.focus({preventScroll:true});
      if (relock) resume();
    }
    relock = false;
  }
  get('.close').onclick = () => close();
  dialog.oncancel = e => { e.preventDefault(); close(); };
  offer.onclick = open;
  function busy(on) {
    buy.disabled = on || !size;
    buy.textContent = on ? 'Preparing…' : (size ? 'Checkout' : 'Choose size')+' · '+price;
    buttons.forEach(b=>b.disabled=on);
  }
  async function checkout(pad = false) {
    if (!size || pending || !current || !dialog.open) return;
    const request = pending = new AbortController();
    const timeout = setTimeout(()=>request.abort(),25000);
    let tab;
    // Embedded browsers can reject new windows. Keep the phone handoff usable.
    if (!pad) try { tab = window.open('about:blank','_blank'); } catch {}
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
        if (response.status === 409) message.textContent = 'Checkout closed for this size.';
        throw Error();
      }
      if (request !== pending || request.signal.aborted) { tab?.close(); return; }
      get('.pad-guide').textContent = 'B Back';
      pay.href = result.url;
      buy.hidden = true;
      pay.hidden = false;
      if (!tab || tab.closed) {
        qr(code,result.url);
        code.hidden = false;
        image.hidden = true;
        message.textContent = 'Scan to pay on your phone.';
      }
      pay.focus({preventScroll:true});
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
    show(frame, mode) {
      if (frame === current && device === mode && offer.hidden === (!frame || dialog.open)) return;
      if (frame !== current) {
        close(false);
        current = frame;
        choose(null);
      }
      device = mode;
      get('.pad-guide').hidden = device !== 'pad';
      offer.hidden = !current || dialog.open;
      if (current) {
        const key = device === 'pad' ? 'X' : device === 'touch' ? '' : 'F';
        offer.innerHTML = (key ? '<kbd>'+key+'</kbd> ' : '')+'Gib T · '+price;
        offer.setAttribute('aria-label','Preview a Gib T of your death frame, '+price);
      }
    },
    key(e) {
      if (dialog.open) {
        if (e.code === 'Escape') {
          if (image.classList.contains('zoom')) zoom(false);
          else close();
        } else if (e.code === 'ArrowLeft' || e.code === 'ArrowRight') {
          if (!pending) step(e.code === 'ArrowLeft' ? -1 : 1);
        } else {
          // Keep native button activation and Tab inside the dialog.
          e.stopPropagation();
          return true;
        }
      } else if (!offer.hidden && (e.code === 'KeyF' || e.code === 'KeyE') && !e.metaKey && !e.ctrlKey && !e.altKey) {
        if (!e.repeat) open();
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
        close();
      } else if (!pending) {
        if (input.dleft || input.dright) step(input.dleft ? -1 : 1);
        if (input.select) {
          if (size && !buy.hidden) void checkout(true);
          else if (!size) choose(buttons.includes(document.activeElement) ? document.activeElement.textContent : 'M');
        }
      }
      return true;
    },
  };
}
