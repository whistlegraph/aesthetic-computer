// AC owns this step after Universal Login. A real modal keeps the underlying
// piece inert and gives amount and color controls native keyboard support.
export function supportCard(doc, { handle, verified, afterCheckout, welcome, supporter, sample, request, finish, refresh, checkout, subscribe }) {
  const card = doc.createElement("dialog");
  card.className = "ac-signup ac-support-card";
  card.dataset.acNoTrack = "";
  card.setAttribute("aria-labelledby", "ac-signup-title");
  card.innerHTML = `<style>
    @font-face{font-family:ac-signup;src:url("https://assets.aesthetic.computer/type%2Fwebfonts%2Fywft-processing-bold.woff") format("woff");font-display:swap}
    .ac-support-card::backdrop{background:#50465a url(https://oven.aesthetic.computer/kidlisp-backdrop.webp) center/cover}
    .ac-support-card{--panel:#1d1522;--ink:#f6eaf2;--rim:#937399;--accent:#ff90cf;
      box-sizing:border-box;width:min(440px,calc(100% - 28px));max-height:calc(100dvh - 28px);overflow:auto;
      margin:auto;padding:24px 26px 20px;border:4px solid #ff3fa4;border-radius:26px;
      box-shadow:0 -2px #ffb6dd,0 4px #ad1d69,0 18px 46px #140a1e66;
      background:var(--panel);color:var(--ink);font:20px/1.28 ac-signup,system-ui,sans-serif;
      text-align:center;touch-action:pan-y;pointer-events:auto}
    @media(prefers-color-scheme:light){.ac-support-card{--panel:#fdeef5;--ink:#221729;--rim:#92708b;--accent:#952065}}
    .ac-support-card h1{font:inherit;margin:0 0 12px;overflow-wrap:anywhere}
    .ac-support-card .portrait{background:#27192e;padding:10px 6px 14px;border-radius:15px;margin-bottom:20px}
    .ac-support-card canvas:not([hidden]){display:block;position:static;margin:0 auto 6px;width:min(100%,clamp(118px,31dvh,270px));height:auto;
      image-rendering:auto;filter:drop-shadow(0 3px 2px #120b18) drop-shadow(0 0 1px #dab5ff)}
    .ac-support-card .name{display:flex;flex-wrap:wrap;justify-content:center;font-size:clamp(25px,7vw,38px);line-height:1.2;text-shadow:2px 3px #100917}
    .ac-support-card .name label{position:relative;padding:4px 2px;border-bottom:3px solid currentColor}
    .ac-support-card .name input{position:absolute;inset:0;width:100%;height:100%;opacity:0}
    .ac-support-card p{margin:12px 0 0;text-wrap:balance}
    .ac-support-card button,.ac-support-card input{font:inherit;pointer-events:auto;touch-action:manipulation}
    .ac-support-card button{color:inherit;border:1px solid var(--rim);background:transparent;min-height:46px;border-radius:12px}
    .ac-support-card .name label:focus-within{outline:2px solid var(--accent);outline-offset:-1px;border-radius:4px}
    .ac-support-card button:focus-visible{outline:3px solid var(--accent);outline-offset:3px}
    .ac-support-card button:hover{border-color:var(--accent)}
    .ac-support-card button:disabled{opacity:.65;cursor:wait}
    .ac-support-card,.ac-support-card::backdrop{cursor:url("/aesthetic.computer/cursors/precise.svg") 12 12,auto}
    .ac-support-card button,.ac-support-card .name :is(label,input){cursor:url("/aesthetic.computer/cursors/active.svg") 12 12,pointer}
    .ac-support-card .dismiss{position:absolute;top:6px;right:6px;width:44px;border:none;font:24px system-ui}
    .ac-support-card .custom{border:0;color:var(--accent);font-size:17px;text-decoration:underline;text-underline-offset:4px}
    .ac-support-card .amount{border:1px solid var(--rim);border-radius:12px;padding:8px 14px;margin:auto;width:fit-content}
    .ac-support-card .amount:not([hidden]){display:block}
    .ac-support-card .amount input{width:90px;cursor:text;background:transparent;color:inherit;border:0;user-select:text}
    .ac-support-card .or{display:flex;align-items:center;gap:14px;margin:18px 0 0;font-size:17px}
    .ac-support-card .or::before,.ac-support-card .or::after{content:"";flex:1;border-top:1px solid var(--rim)}
    .ac-support-card .secondary{width:100%;margin-top:16px}
    .ac-support-card .primary,.ac-support-card:has(.or) .secondary{
      --top:#9effcb;--bottom:#58e99f;--shine:#d8ffe7;--edge:#116744;--base:#093a2b;
      box-sizing:border-box;width:100%;min-height:56px;padding:6px 10px;margin:18px 0 6px;border:2px solid var(--edge);
      background:linear-gradient(var(--top),var(--bottom));color:#093528;
      box-shadow:inset 0 3px var(--shine),0 4px var(--edge),0 6px var(--base)}
    .ac-support-card:has(.or) .secondary{
      --top:#e6d6ff;--bottom:#bf9aff;--shine:#fbf4ff;--edge:#65329c;--base:#37145d;
      color:#281044;margin-top:0}
    .ac-support-card .amount{margin-top:14px}
    .ac-support-card .custom{margin-top:6px}
    .ac-support-card :is(.primary,.secondary):focus-visible{outline-offset:6px}
    .ac-support-card :is(.primary,.secondary):hover{background:var(--top,var(--panel))}
    .ac-support-card :is(.primary,.secondary):active{transform:translateY(3px);box-shadow:0 2px var(--base,var(--rim))}
    .ac-support-card [role=status]:not(:empty){display:block;color:var(--accent);margin-top:12px}
  </style>
  <button type="button" class="dismiss" aria-label="Close">×</button>
  <h1 id="ac-signup-title"></h1>
  <div class="portrait">
    <canvas width="480" height="300" aria-hidden="true"></canvas>
    <div class="name" aria-hidden="true"></div>
  </div>
  <button type="button" class="secondary" autofocus>Enter</button>
  <div class="or">OR</div>
  <p class="description"></p><div class="content"></div>
  <span role="status" aria-live="polite"></span>`;
  const $ = selector => card.querySelector(selector);
  const title = $("h1"), name = $(".name"), description = $(".description");
  const content = $(".content"), status = $("[role=status]"), skip = $(".secondary");
  const text = "@" + handle;
  // The colored rendering is the visible name. Keep the full name together for speech.
  title.textContent = welcome ? "Welcome back" : "You’re";
  title.setAttribute("aria-label", title.textContent + " " + text);
  skip.onclick = $(".dismiss").onclick = finish;
  card.oncancel = event => { event.preventDefault(); finish(); };
  for (const type of ["keydown", "keyup", "keypress", "pointerdown", "pointerup", "click", "wheel", "touchstart", "touchend"])
    card.addEventListener(type, event => event.stopPropagation());

  // CSS colors in hex for the native color inputs, with a contrasting @.
  const samples = [
    ["#ffd700", "#ff69b4"], ["#ff69b4", "#7fffd4"], ["#00bfff", "#ffd700"],
    ["#adff2f", "#dda0dd"], ["#ffa500", "#87cefa"],
  ];
  const initial = Array.isArray(sample) && sample.length === 2 &&
    sample.every(c => typeof c === "string" && /^#[0-9a-f]{6}$/i.test(c)) ? sample : samples[0];
  const colors = Array.from(text, (_, i) => initial[i ? 1 : 0]);
  let editable = false, cycling = !supporter && !afterCheckout;

  function blend(a, b, mix) {
    if (!mix) return a;
    return "#" + [1, 3, 5].map(i => {
      const from = parseInt(a.slice(i, i + 2), 16), to = parseInt(b.slice(i, i + 2), 16);
      return Math.round(from + (to - from) * mix).toString(16).padStart(2, "0");
    }).join("");
  }

  // One clock for the letters and the pal. Hold each pair, then ease into
  // the next over the last 600 ms, without rebuilding the DOM.
  function sampleFrame(seconds) {
    if (!cycling) return 0;
    const index = Math.floor(seconds / 3) % samples.length;
    const progress = Math.max(0, (seconds % 3 - 2.4) / .6);
    const mix = progress * progress * (3 - 2 * progress);
    const from = samples[index], to = samples[(index + 1) % samples.length];
    const at = blend(from[0], to[0], mix), letters = blend(from[1], to[1], mix);
    if (at !== colors[0] || letters !== colors[1]) {
      colors.fill(letters);
      colors[0] = at;
      colors.forEach((color, i) => { name.children[i].style.color = color; });
    }
    return Math.sin(progress * Math.PI) ** 2;
  }
  const canvas = $("canvas");
  let redraw = () => {};
  // A missing preview must never block entry or the color editor.
  import("./rax-handle-preview.mjs").then(({ handlePreview }) => {
    if (!card.isConnected) return;
    redraw = handlePreview(canvas, sampleFrame, handle);
    redraw(colors);
  }).catch(() => { canvas.hidden = true; });
  function paint() {
    redraw(colors);
    name.replaceChildren();
    if (editable) name.removeAttribute("aria-hidden");
    Array.from(text).forEach((letter, i) => {
      const glyph = doc.createElement(editable ? "label" : "span");
      glyph.textContent = letter;
      glyph.style.color = colors[i];
      if (editable) {
        const input = doc.createElement("input");
        input.type = "color";
        input.setAttribute("aria-label", "Color for " + letter + " at position " + (i + 1));
        input.value = colors[i];
        input.oninput = () => {
          glyph.style.color = colors[i] = input.value;
          redraw(colors);
        };
        glyph.append(input);
      }
      name.append(glyph);
    });
  }
  paint();

  async function loadPalette() {
    const response = await fetch("/api/handle-colors?handle=" + encodeURIComponent(handle), {
      credentials: "omit", referrerPolicy: "no-referrer", cache: "no-store", signal: AbortSignal.timeout(4000)
    });
    if (!response.ok) throw Error();
    const { colors: saved } = await response.json();
    if (saved === null) { cycling = true; return; }
    if (!Array.isArray(saved) || saved.length !== colors.length) throw Error();
    const rgb = saved.map(({ r, g, b }) => [r, g, b]);
    if (!rgb.flat().every(v => Number.isInteger(v) && v >= 0 && v <= 255)) throw Error();
    rgb.forEach((channels, i) => { colors[i] = "#" + channels.map(v => v.toString(16).padStart(2, "0")).join(""); });
    paint();
  }

  function continueBelow() {
    $(".or")?.remove();
    skip.textContent = "Continue";
    card.append(skip);
  }

  function editor() {
    status.textContent = "";
    description.textContent = "Tap a letter to change its color.";
    continueBelow();
    cycling = false;
    editable = true;
    paint();
    if (card.open) name.querySelector("input").focus();
    content.innerHTML = '<button type="button" class="primary">Save colors</button>';
    const save = $(".primary");
    save.onclick = async () => {
      save.disabled = true;
      status.textContent = "Saving…";
      const rgb = colors.map(hex => {
        const [r, g, b] = hex.slice(1).match(/../g).map(v => parseInt(v, 16));
        return { r, g, b };
      });
      try {
        await request("/api/handle-colors", { method: "POST", body: JSON.stringify({ handle, colors: rgb }) });
        if (card.isConnected) finish();
      } catch {
        status.textContent = "Couldn’t save colors. Try again or edit them later in handle.";
        save.disabled = false;
      }
    };
  }

  // A return URL is never a receipt. Keep checkout unavailable while Stripe
  // catches up, and let the person leave without being billed a second time.
  async function confirmSupport() {
    cycling = false;
    continueBelow();
    description.textContent = "Checking your subscription…";
    content.replaceChildren();
    try {
      const result = await request("/api/give-status", { signal: AbortSignal.timeout(5000) });
      if (result.monthlySupporter === true) return editor();
    } catch { /* The same retry works if billing is temporarily unavailable. */ }
    description.textContent = "We can’t confirm your subscription yet. Check again or set colors later in handle.";
    content.innerHTML = '<button type="button" class="primary">Check again</button>';
    $(".primary").onclick = confirmSupport;
  }

  function offer() {
    description.textContent = "Customize your handle colors";
    content.innerHTML = `<form>
      <label class="amount" hidden>$<input aria-label="Amount in US dollars per month" type="number" min="1" max="2500" step=".01" inputmode="decimal" required value="8"></label>
      <button type="submit" class="primary"></button>
      <button class="custom" type="button">Choose another amount</button>
    </form>`;
    const amount = $(".amount input"), button = $(".primary");
    const update = () => {
      button.textContent = amount.validity.valid ? "Subscribe $" + amount.valueAsNumber + " / month" : "Subscribe";
    };
    amount.oninput = update;
    $(".custom").onclick = () => {
      $(".custom").hidden = true;
      $(".amount").hidden = false;
      amount.focus();
      amount.select();
    };
    update();
    $("form").onsubmit = async event => {
      event.preventDefault();
      if (button.disabled || !amount.validity.valid) return;
      const cents = Math.round(amount.valueAsNumber * 100);
      let leaving = false;
      button.disabled = true;
      amount.disabled = $(".custom").disabled = true;
      cycling = false;
      subscribe();
      try {
        if (!verified) {
          const current = await request("/api/signup-status");
          if (!current.verified) {
            status.textContent = "Open your verification email, then press Subscribe again.";
            return;
          }
          await refresh();
          verified = true;
        }
        if (!card.isConnected) return;
        status.textContent = "Opening checkout…";
        const result = await request("/api/give", { method: "POST", body: JSON.stringify({
          amount: cents, currency: "usd", recurring: true, source: "signup",
        }) });
        const url = new URL(result.url);
        if (!["https://checkout.stripe.com", "https://pay.aesthetic.computer"].includes(url.origin)) throw Error();
        if (card.isConnected) { checkout(url.href, colors.slice(0, 2)); leaving = true; }
      } catch (error) {
        if (error.code === "already_supporting") return confirmSupport();
        status.textContent = "Couldn’t open checkout. Try again or press Enter.";
      } finally {
        if (!leaving) {
          if (button.isConnected) cycling = true;
          for (const control of content.querySelectorAll("button, input")) control.disabled = false;
        }
      }
    };
  }
  if (afterCheckout) void confirmSupport();
  else if (supporter) {
    description.textContent = "Thanks for supporting Aesthetic Computer!";
    content.innerHTML = '<button type="button" class="primary">Edit handle colors</button>';
    const edit = $(".primary");
    // Do not overwrite a returning subscriber's colors with the example
    // palette if their initial lookup failed or is still underway.
    const load = async () => {
      status.textContent = "";
      edit.disabled = true;
      try {
        await loadPalette();
        edit.onclick = editor;
        return true;
      } catch {
        status.textContent = "Couldn’t load colors. Tap Edit to retry.";
        edit.onclick = async () => { if (await load() && card.isConnected) editor(); };
      } finally {
        edit.disabled = false;
      }
    };
    void load();
  } else offer();
  return card;
}
