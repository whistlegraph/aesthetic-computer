// AC owns this step after Universal Login. A real modal keeps the underlying
// piece inert and gives amount and color controls native keyboard support.
export function supportCard(doc, {
  handle, verified, afterCheckout, welcome, supporter, sample,
  request, finish, refresh, checkout, onOfferShown, subscribe,
}) {
  const card = doc.createElement("dialog");
  card.className = "ac-signup ac-support-card";
  card.dataset.acNoTrack = "";
  card.setAttribute("aria-labelledby", "ac-signup-title");
  card.innerHTML = `<style>
    @font-face{font-family:ac-signup;src:url("https://assets.aesthetic.computer/type%2Fwebfonts%2Fywft-processing-bold.woff") format("woff");font-display:swap}
    .ac-support-card::backdrop{background:#50465a url(https://oven.aesthetic.computer/kidlisp-backdrop.webp) center/cover}
    .ac-support-card{--panel:#1d1522;--ink:#f6eaf2;--rim:#937399;--accent:#ff90cf;
      box-sizing:border-box;width:440px;max-width:calc(100% - 28px);max-height:calc(100dvh - 28px);overflow:auto;
      margin:auto;padding:20px;border:4px solid #ff3fa4;border-radius:26px;
      box-shadow:0 -2px #ffb6dd,0 4px #ad1d69,0 18px 46px #140a1e66;
      background:var(--panel);color:var(--ink);font:20px/1.28 ac-signup,system-ui,sans-serif;
      text-align:center;touch-action:pan-y;pointer-events:auto}
    @media(prefers-color-scheme:light){.ac-support-card{--panel:#fdeef5;--ink:#221729;--rim:#92708b;--accent:#952065}}
    .ac-support-card .portrait{container-type:inline-size;--pals:min(100cqi,clamp(118px,31dvh,270px));--offset:min(5cqi,16px);
      background:#27192e;padding:18px 10px 12px;border-radius:16px}
    .ac-support-card h1{position:relative;display:grid;width:fit-content;box-sizing:border-box;max-width:90%;
      margin:0 auto 14px;padding:9px 16px 10px;border-radius:18px;background:#e4d9ff;color:#28183d;
      font:inherit;font-size:clamp(18px,8cqi,23px);line-height:1.12;overflow-wrap:anywhere;
      filter:drop-shadow(0 3px #130d1d);left:var(--offset)}
    /* The ghost's head rests 16% of the canvas width right of center. */
    .ac-support-card h1::after{content:"";position:absolute;top:calc(100% - 1px);left:calc(50% + var(--pals) * .16 - var(--offset) - 17px);
      width:18px;height:15px;background:inherit;clip-path:polygon(0 0,100% 0,100% 100%)}
    .ac-support-card .portrait:has(canvas[hidden]) h1{left:0;margin-bottom:0}
    .ac-support-card .portrait:has(canvas[hidden]) h1::after{display:none}
    .ac-support-card h1 span{grid-area:1/1}
    .ac-support-card .hint,.ac-support-card .portrait:has(.handle:is(:hover,:focus-visible)) .greeting{visibility:hidden}
    .ac-support-card .portrait:has(.handle:is(:hover,:focus-visible)) .hint{visibility:visible}
    .ac-support-card canvas:not([hidden]){display:block;position:static;margin:0 auto;width:var(--pals);height:auto;
      image-rendering:auto;filter:drop-shadow(0 3px 2px #120b18) drop-shadow(0 0 1px #dab5ff)}
    .ac-support-card .name{display:block;font-size:clamp(18px,calc((100cqi - var(--space,0px)) / var(--letters) * 1.7),min(12cqi,38px));
      line-height:1.2;text-shadow:2px 3px #100917;overflow-wrap:anywhere;text-wrap:balance}
    .ac-support-card .name .dark-ink{-webkit-text-stroke:clamp(2px,.1em,3px) #e4d9ff;paint-order:stroke fill;text-shadow:none}
    .ac-support-card .portrait>.name,.ac-support-card button.handle{margin:10px auto 0;padding:12px 0}
    .ac-support-card button.handle{--space:56px;position:relative;display:block;max-width:100%;min-width:min(114px,100%);min-height:54px;
      padding-inline:calc(var(--space) / 2);border:0;color:#d1bced}
    .ac-support-card .handle svg{position:absolute;right:2px;top:50%;transform:translateY(-50%);width:19px;height:19px}
    .ac-support-card .handle:is(:hover,:focus-visible){background:#463058;color:#fff;outline-color:#e4d9ff}
    .ac-support-card .name[role=group]{font-size:clamp(24px,10cqi,34px);line-height:1}
    .ac-support-card .name label{box-sizing:border-box;position:relative;display:inline-grid;vertical-align:middle;place-items:center;
      margin:3px 1.5px;width:clamp(24px,9cqi,34px);min-height:44px;
      background:#3a2945;border-radius:5px;border-bottom:3px solid currentColor}
    .ac-support-card .name input{position:absolute;inset:0;width:100%;height:100%;margin:0;opacity:0}
    .ac-support-card p{margin:24px 0 0;text-wrap:balance}
    .ac-support-card p:empty{display:none}
    .ac-support-card button,.ac-support-card input{font:inherit;pointer-events:auto;touch-action:manipulation}
    .ac-support-card button{color:inherit;border:1px solid var(--rim);background:transparent;min-height:46px;border-radius:12px}
    .ac-support-card .name label:is(:focus-within,:hover){outline:2px solid #e4d9ff;outline-offset:0;background:#543966}
    .ac-support-card button:focus-visible{outline:3px solid var(--accent);outline-offset:3px}
    .ac-support-card button:hover{border-color:var(--accent)}
    .ac-support-card button:disabled{opacity:.65;cursor:wait}
    .ac-support-card,.ac-support-card::backdrop{cursor:url("/aesthetic.computer/cursors/precise.svg") 12 12,auto}
    .ac-support-card button,.ac-support-card .name :is(label,input){cursor:url("/aesthetic.computer/cursors/active.svg") 12 12,pointer}
    .ac-support-card .custom{border:0;color:var(--accent);font-size:17px;text-decoration:underline;text-underline-offset:4px}
    .ac-support-card .amount{border:1px solid var(--rim);border-radius:12px;padding:8px 14px;margin:auto;width:fit-content}
    .ac-support-card .amount:not([hidden]){display:block}
    .ac-support-card .amount input{width:90px;cursor:text;background:transparent;color:inherit;border:0;user-select:text}
    .ac-support-card .secondary{width:100%;margin-top:16px}
    .ac-support-card .primary,.ac-support-card .enter{
      --top:#9effcb;--bottom:#58e99f;--shine:#d8ffe7;--edge:#116744;--base:#093a2b;
      box-sizing:border-box;width:100%;min-height:56px;padding:6px 10px;margin:14px 0 6px;border:2px solid var(--edge);
      background:linear-gradient(var(--top),var(--bottom));color:#093528;
      box-shadow:inset 0 3px var(--shine),0 4px var(--edge),0 6px var(--base)}
    .ac-support-card .enter{
      --top:#e6d6ff;--bottom:#bf9aff;--shine:#fbf4ff;--edge:#65329c;--base:#37145d;
      color:#281044;margin-top:20px}
    .ac-support-card .amount{margin-top:14px}
    .ac-support-card .custom{margin-top:6px}
    .ac-support-card :is(.primary,.enter):focus-visible{outline-offset:7px}
    .ac-support-card :is(.primary,.secondary):hover{background:var(--top,var(--panel))}
    .ac-support-card :is(.primary,.secondary):active{transform:translateY(3px);box-shadow:0 2px var(--base,var(--rim))}
    .ac-support-card [role=status]:not(:empty){display:block;color:var(--accent);margin-top:12px}
    @media(max-width:380px),(max-height:650px){
      .ac-support-card{padding:14px;font-size:18px}
      .ac-support-card .portrait{padding:14px 6px 8px}
      .ac-support-card .portrait>.name,.ac-support-card button.handle{margin-top:6px;padding-block:10px}
    }
    @media(max-height:600px){
      .ac-support-card .portrait{padding-block:10px 6px}
      .ac-support-card .portrait>.name{padding-block:6px}
      .ac-support-card .primary,.ac-support-card .enter{min-height:48px;margin-top:12px}
      .ac-support-card p{margin-top:16px}
      .ac-support-card .custom{margin-top:2px;min-height:44px;padding-block:4px}
    }
    @media(max-height:525px) and (max-width:559px){
      .ac-support-card:has(form) .portrait{--pals:min(100cqi,20dvh)}
      .ac-support-card:has(form) h1{padding-block:5px}
    }
    @media(min-width:560px) and (max-height:600px){
      .ac-support-card[open]{width:680px;display:grid;grid-template-columns:minmax(260px,1fr) minmax(0,1fr);gap:18px;align-items:center}
      .ac-support-card .portrait{--pals:min(100cqi,clamp(100px,100dvh - 218px,255px))}
      .ac-support-card .enter{margin-top:0}
    }
  </style>
  <div class="portrait">
    <h1 id="ac-signup-title"><span class="greeting"></span><span class="hint" aria-hidden="true"></span></h1>
    <canvas width="480" height="300" aria-hidden="true"></canvas>
    <span class="name" aria-hidden="true"></span>
  </div>
  <div class="actions">
    <button type="button" class="secondary enter" autofocus>Enter</button>
    <p class="description"></p><div class="content"></div>
    <span role="status" aria-live="polite"></span>
  </div>`;
  const $ = selector => card.querySelector(selector);
  const title = $("h1"), name = $(".name"), description = $(".description");
  const content = $(".content"), status = $("[role=status]"), skip = $(".secondary");
  const text = "@" + handle;
  // The colored rendering is the visible name. Keep the full name together for speech.
  $(".greeting").textContent = welcome ? "Welcome back" : "Welcome!";
  title.setAttribute("aria-label", (welcome ? "Welcome back " : "Welcome ") + text);
  name.style.setProperty("--letters", text.length);
  skip.onclick = finish;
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

  function rgb(hex) {
    const value = parseInt(hex.slice(1), 16);
    return { r: value >> 16, g: value >> 8 & 255, b: value & 255 };
  }

  // The portrait is dark in both themes. Outline dim letters without
  // changing the ink used by the pal, color picker or saved palette.
  function tint(glyph, hex) {
    const { r, g, b } = rgb(hex);
    glyph.style.color = hex;
    glyph.classList.toggle("dark-ink", .299 * r + .587 * g + .114 * b < 120);
  }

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
      colors.forEach((color, i) => tint(name.children[i], color));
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
    Array.from(text).forEach((letter, i) => {
      const glyph = doc.createElement(editable ? "label" : "span");
      glyph.textContent = letter;
      tint(glyph, colors[i]);
      if (editable) {
        const input = doc.createElement("input");
        input.type = "color";
        input.setAttribute("aria-label", "Color for " + letter + " at position " + (i + 1));
        input.value = colors[i];
        input.oninput = () => {
          colors[i] = input.value;
          tint(glyph, input.value);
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

  function continueBelow(label = "Continue") {
    skip.classList.remove("enter");
    skip.textContent = label;
    $(".actions").append(skip);
  }

  function editor() {
    status.textContent = "";
    description.textContent = "";
    $(".greeting").textContent = "Pick a letter";
    title.setAttribute("aria-label", "Pick a letter in " + text + " to change its color");
    continueBelow("Enter without saving");
    cycling = false;
    editable = true;
    name.removeAttribute("aria-hidden");
    name.setAttribute("role", "group");
    name.setAttribute("aria-label", "Handle colors");
    paint();
    if (card.open) name.querySelector("input").focus();
    content.innerHTML = '<button type="button" class="primary">Save colors</button>';
    const save = $(".primary");
    save.onclick = async () => {
      save.disabled = true;
      status.textContent = "Saving…";
      try {
        await request("/api/handle-colors", { method: "POST", body: JSON.stringify({ handle, colors: colors.map(rgb) }) });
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
    // The initial offer is built before showModal(). On login it opens later.
    queueMicrotask(() => { if (card.open) onOfferShown?.(); });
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
  // On login the handle is the color control. Hover and keyboard focus only
  // change the pal's hint. Opening the editor or offer takes an explicit press.
  function welcomeHandle() {
    const edit = doc.createElement("button");
    edit.type = "button";
    edit.className = "handle";
    edit.setAttribute("aria-label", (supporter ? "Edit handle colors for " : "See color options for ") + text);
    edit.innerHTML = `<svg aria-hidden="true" viewBox="0 0 20 20" fill="currentColor">
      <path d="M13 4l3-3 4 4-3 3zM2 15l10-10 4 4-10 10H2z"/>
    </svg>`;
    $(".hint").textContent = supporter ? "Edit colors" : "Color options";
    name.replaceWith(edit);
    edit.prepend(name);

    // A tap during the lookup should wait for the saved palette. Never let
    // the example colors overwrite a palette we couldn't read.
    async function load() {
      status.textContent = "";
      try {
        await loadPalette();
        return true;
      } catch {
        status.textContent = "Couldn’t load colors. Tap your handle to retry.";
        palette = null;
        return false;
      }
    }
    let palette = supporter && load();
    edit.onclick = async () => {
      edit.disabled = true;
      if (supporter && !await (palette || load())) {
        edit.disabled = false;
        edit.focus();
        return;
      }
      if (!card.isConnected) return;
      edit.replaceWith(name);
      $(".hint").textContent = "";
      if (supporter) editor();
      else {
        offer();
        skip.focus();
      }
    };
  }
  if (afterCheckout) void confirmSupport();
  else if (welcome) welcomeHandle();
  else offer();
  return card;
}
