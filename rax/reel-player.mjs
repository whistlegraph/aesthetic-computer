import { joinCode } from './hud.mjs';

export function openReelPlayer(origin, onClose) {
  const panel = document.createElement('section'), frame = document.createElement('iframe');
  const status = document.createElement('span');
  panel.setAttribute('aria-label', 'Death replay');
  panel.style.cssText = 'position:fixed;inset:0;z-index:10000;background:#121212;color:white;font:14px monospace';
  frame.title = 'Scrubbable death replay';
  frame.allow = 'autoplay';
  frame.style.cssText = 'width:100%;height:100%;border:0;display:block';
  frame.src = origin + '/video~rax-preview';
  status.style.cssText = 'position:absolute;top:8px;right:8px;color:white;background:#171717;padding:4px';
  status.textContent = 'Replay';
  const note = document.createElement('a');
  note.href = 'https://notepat.com/'; note.target = '_blank'; note.rel = 'noopener';
  note.textContent = 'notepat.com';
  note.style.cssText = 'position:absolute;right:8px;bottom:48px;color:white;background:#171717;padding:3px 5px;text-decoration:none';
  const back = document.createElement('button');
  back.type = 'button'; back.textContent = 'Back'; back.onclick = onClose;
  back.style.cssText = 'position:absolute;left:6px;bottom:6px;background:#111;color:#fff;border:1px solid white;padding:5px 9px';
  panel.append(frame, status, note, back);
  let ready = false, preview, postedCode, sent = false;
  const deliver = () => {
    if (!ready || !preview || sent) return;
    sent = true;
    frame.contentWindow.postMessage({ type: 'rax:replay', preview }, origin);
    if (postedCode) frame.contentWindow.postMessage({ type: 'rax:replay-posted', code: postedCode }, origin);
  };
  const message = event => {
    if (event.source !== frame.contentWindow || event.origin !== origin) return;
    if (event.data?.type === 'rax:replay-playing') back.hidden = true;
    if (event.data?.type === 'rax:replay-back') onClose();
    if (event.data?.type === 'rax:replay-ready') { ready = true; deliver(); }
  };
  window.addEventListener('message', message);
  document.exitPointerLock?.();
  document.body.append(panel);
  frame.focus();
  return {
    preview(blob) { preview = blob; deliver(); },
    status(text) { status.textContent = text; status.hidden = !text; },
    retry(text, action) {
      status.hidden = false;
      const button = document.createElement('button');
      button.type = 'button'; button.textContent = 'Retry'; button.onclick = action;
      status.replaceChildren(text + ' ', button);
    },
    posted(tape) {
      postedCode = tape.code;
      if (sent) frame.contentWindow.postMessage({ type: 'rax:replay-posted', code: postedCode }, origin);
      const cells = joinCode(tape.url);
      if (!cells) return;
      const link = document.createElement('a'), qr = document.createElement('canvas');
      link.href = tape.url; link.target = '_blank'; link.rel = 'noopener';
      link.setAttribute('aria-label', 'Open tape !' + tape.code);
      link.style.cssText = 'display:grid;justify-items:center;color:white;text-decoration:none';
      qr.width = qr.height = cells.length + 8;
      const ctx = qr.getContext('2d'); ctx.fillStyle = 'white'; ctx.fillRect(0, 0, qr.width, qr.height);
      ctx.fillStyle = 'black';
      cells.forEach((row, y) => row.forEach((dark, x) => { if (dark) ctx.fillRect(x + 4, y + 4, 1, 1); }));
      qr.style.cssText = 'width:' + qr.width * 2 + 'px;image-rendering:pixelated';
      link.append(qr, '!' + tape.code);
      status.hidden = false; status.replaceChildren(link);
    },
    close() { window.removeEventListener('message', message); panel.remove(); }
  };
}
