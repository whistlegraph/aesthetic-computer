// Content script in an isolated world. Use the site's actual player, chat
// and composer. No account data, chat text or draft crosses a tab boundary.
(() => {
  if (window.top !== window || !globalThis.chrome?.runtime?.id) return;
  const initial = new URL(location.href);
  const marked = initial.hash === "#rax-wall";
  chrome.runtime.sendMessage({type:"wall",marked}).then(async settings => {
    if (!settings?.site) return;
    if (document.readyState === "loading")
      await new Promise(resolve => document.addEventListener("DOMContentLoaded", resolve, {once:true}));
    mount(settings.site);
  }).catch(()=>{});

  const one = (root,sel) => root?.querySelector(sel);
  const all = (root,sel) => [...(root?.querySelectorAll(sel)||[])];
  const clean = text => String(text||"").normalize("NFKC")
    .replace(/[\u061c\u200e\u200f\u202a-\u202e\u2066-\u2069]/g,"").replace(/\s+/gu," ").trim();
  const text = node => {
    if (!node) return "";
    if (node.nodeType===3) return node.textContent;
    if (node.tagName==="IMG") return node.alt||"";
    if (node.matches?.("button,script,style,[hidden],[aria-hidden=true]")) return "";
    return [...node.childNodes].map(text).join("");
  };
  const number = /(?:^|\s)(\d[\d,.]*(?:\s?[kmb])?)(?:\s|$)/i;

  // A replay's views, likes, gift points, subscriber totals and chat badges
  // are never concurrent viewers. Use a dash when counts are unavailable.
  function count(site) {
    if (site==="YouTube") {
      for (const el of all(document,"#count .view-count,#count yt-formatted-string,#view-count,.ytp-view-count,.ytp-live-viewers,[aria-label*='watching' i]")) {
        const label = clean(el.getAttribute("aria-label")||el.textContent);
        const match = /([\d][\d.,]*(?:\s?[kmb])?)\s+(?:people )?watching(?: now)?\b/i.exec(label);
        if (match) return match[1];
      }
    } else if (site==="Twitch") {
      const el=one(document,'[data-a-target="animated-channel-viewers-count"],[data-a-target="channel-viewers-count"]');
      return clean(el?.textContent).match(number)?.[1];
    } else {
      const el=one(document,'[data-e2e="live-viewer-count"],[data-e2e="live-viewers-count"],[data-e2e="viewer-count"]');
      const n=clean(el?.textContent).match(number)?.[1];
      if (n) return n;
      const chat=one(document,'[data-e2e="live-chat-container"]');
      // Some LIVE pages use a "Viewers · N" header above the conversation.
      // Match only a small, isolated header, never a viewer's chat line.
      const scope=chat?.parentElement?.parentElement || document;
      for (const tag of all(scope,'h2,h3,h4,span,div,button')) {
        if (tag.childElementCount>5 || tag.closest('[data-e2e="chat-message"],[data-e2e="enter-message"],[contenteditable]')) continue;
        const value=tag.textContent;
        if (!value || value.length>38) continue;
        const match=/^Viewers\s*[·•:]?\s*([\d][\d.,]*[kmb]?)$/i.exec(clean(value));
        if (match) return match[1];
      }
    }
  }

  function read(site) {
    if (site==="YouTube") {
      const panel=one(document,"ytd-live-chat-frame#chat,iframe#chatframe");
      const frame=panel?.matches("iframe") ? panel : one(panel,"iframe#chatframe,iframe");
      let root;
      try {root=frame?.contentDocument;} catch {}
      const rows=all(root,"yt-live-chat-text-message-renderer,yt-live-chat-paid-message-renderer").slice(-5)
        .map(r=>[text(one(r,"#author-name")),text(one(r,"#message"))]);
      return {panel,rows,editor:one(root,'#input[contenteditable="true"],yt-live-chat-text-input-field-renderer [contenteditable="true"]')};
    }
    if (site==="Twitch") {
      const editor=one(document,'[data-a-target="chat-input"] [contenteditable="true"],[data-a-target="chat-input"][contenteditable],textarea[data-a-target="chat-input"]');
      const panel=editor?.closest(".chat-room,.stream-chat,[data-test-selector='chat-room-component-layout']") ||
        one(document,".stream-chat,.chat-room,[data-test-selector='chat-room-component-layout']");
      const rows=all(panel||document,".chat-line__message").slice(-5).map(r=>{
        const user=one(r,"[data-a-target=chat-message-username],.chat-author__display-name");
        const words=one(r,'[data-test-selector="chat-line-message-body"],.message');
        const parts=all(r,'[data-a-target="chat-message-text"],.text-fragment,img.chat-image');
        return [text(user), words ? text(words) : parts.map(text).join("")];
      });
      return {panel,rows,editor};
    }
    const chat=one(document,'[data-e2e="live-chat-container"]');
    let panel=chat,editor;
    const controls='[data-e2e="comment-input"] [contenteditable="true"],[contenteditable="true"][role="textbox"],[data-e2e="comment-input"][contenteditable="true"],textarea';
    for(let node=chat, i=0;node && node!==document.body && i<5;node=node.parentElement,i++) {
      if (one(node,"video")) break;
      const entry=one(node,controls);
      if (entry) {panel=node;editor=entry;break;}
    }
    const rows=all(chat||document,'[data-e2e="chat-message"]').slice(-5).map(r=>{
      const author=one(r,'[data-e2e="message-owner-name"]');
      const body=one(r,'[data-e2e="message-content"],[data-e2e="chat-message-content"]') || r.children[1]?.children[1];
      if (!author || !body || body.contains(author)) return [];
      return [text(author),text(body)];
    });
    return {panel,rows,editor};
  }

  // The selectors only have an effect while this particular preview is on.
  // Removing the attributes restores the exact page, including unsent text.
  const styleText = `
    html[data-rax-view],html[data-rax-view] body {overflow:hidden!important;overscroll-behavior:none!important}
    [data-rax-parent] {
      contain:none!important;transform:none!important;filter:none!important;perspective:none!important;
      will-change:auto!important;isolation:auto!important;z-index:auto!important;overflow:visible!important;
      container-type:normal!important;clip-path:none!important;content-visibility:visible!important
    }
    video[data-rax-video] {
      display:block!important;position:fixed!important;inset:0!important;width:100vw!important;height:100dvh!important;
      max-width:none!important;max-height:none!important;min-width:0!important;min-height:0!important;
      object-fit:contain!important;object-position:center!important;background:#07080b!important;
      z-index:2147483500!important;transform:none!important;margin:0!important;border-radius:0!important;
    }
    [data-rax-native] {
      position:fixed!important;display:block!important;box-sizing:border-box!important;
      left:10px!important;bottom:10px!important;right:10px!important;top:auto!important;margin:0!important;
      width:calc(100vw - 20px)!important;min-width:0!important;max-width:none!important;
      height:clamp(200px,46dvh,610px)!important;max-height:calc(100dvh - 120px)!important;
      overflow:auto!important;z-index:2147483550!important;border:1px solid #777!important;
      border-radius:13px!important;background:#18181b!important;box-shadow:0 0 40px #0008;
      transform:none!important;visibility:visible!important;pointer-events:auto!important;
    }
    [data-rax-native] iframe#chatframe {width:100%!important;height:100%!important}
  `;

  const labels = {
    YouTube: { color:"#ff696e", glyph:["..........",".rrrrrrrr.","rrroorrrrr","rrroooorrr","rrroooorrr","rrroorrrrr",".rrrrrrrr.",".........."] },
    Twitch: { color:"#c7a2ff", glyph:[".vvvvvvvvv","vvooooooov","vvookokoov","vvookokoov","vvooooooov","vvooooovv.","vvvvvoov..","..vvov....","..vvv....."] },
    TikTok: { color:"#57f5e9", glyph:[".....coo..",".....coor.",".....cooor",".....co.ro","..cc.cor..","co.r.cor..","co..coor..","co..coor..",".ooooor...","..rrrr...."] }
  };
  function logo(site) {
    const rows=labels[site].glyph;
    const canvas=document.createElement("canvas");
    canvas.width=10;canvas.height=rows.length;
    const context=canvas.getContext("2d");
    const palette={r:"#ff2755",v:"#995aff",c:"#28e7ed",o:"#fff",k:"#141321"};
    rows.forEach((row,y)=>[...row].forEach((k,x)=>{
      if(palette[k]){context.fillStyle=palette[k];context.fillRect(x,y,1,1);}
    }));
    return canvas;
  }
  const ui = `
    :host{all:initial!important;display:block!important;pointer-events:none!important;position:fixed!important;
      inset:0!important;z-index:2147483600!important;box-sizing:border-box!important;isolation:isolate!important}
    *{box-sizing:border-box}
    #hud{--gap:clamp(10px,2.6vw,24px);position:absolute;inset:0;color:#fff;
      font:550 clamp(14px,2.4vw,22px)/1.3 system-ui,sans-serif;letter-spacing:-.01em;
      background:linear-gradient(#0304088c,transparent 16%,transparent 65%,#02030994)}
    .bar,.actions,.brand,.stat,button{display:flex;align-items:center;gap:.54em}
    .bar{position:absolute;top:var(--gap);left:var(--gap);right:var(--gap);gap:8px}
    .brand,.stat,button,.line{background:#080a10de;box-shadow:0 2px 8px #0002;border:1px solid #ffffff2e;border-radius:2em}
    .brand,.stat,button{font:inherit;line-height:1.35;padding:.44em .77em;min-height:36px;color:inherit}
    .brand{font-weight:760;letter-spacing:-.02em}
    .stat{font-variant-numeric:tabular-nums;gap:.36em}
    .stat svg{color:var(--ink)}
    .brand canvas{width:1.22em;height:auto;image-rendering:pixelated}
    button{pointer-events:auto;cursor:pointer;justify-content:center;user-select:none}
    button:hover{background:#222839}
    button:focus-visible{outline:3px solid white;outline-offset:3px}
    svg{display:block;width:1.13em;height:1.13em;fill:none;stroke:currentColor;stroke-width:1.85;stroke-linecap:round;stroke-linejoin:round}
    .actions{margin-left:auto;gap:8px}
    .icon{padding:.44em;min-width:36px;aspect-ratio:1}
    .comments{position:absolute;left:var(--gap);right:var(--gap);bottom:calc(2 * var(--gap) + 2.9em);
      display:flex;flex-direction:column;align-items:flex-start;justify-content:flex-end;gap:.32em;
      max-height:min(38dvh,19em);overflow:hidden;text-shadow:0 1px 3px #000}
    .line{max-width:100%;overflow-wrap:anywhere;font-weight:520;line-height:1.4;
      padding:.34em .72em;border-radius:14px 14px 14px 4px;background:#080a10db;flex-shrink:0;
      display:-webkit-box;-webkit-box-orient:vertical;-webkit-line-clamp:2;overflow:hidden}
    bdi{font-weight:750;color:var(--ink);margin-right:.44em}
    #reply{position:absolute;left:var(--gap);bottom:var(--gap);background:var(--ink);color:#070910;
      font-weight:690;gap:.48em;padding:.56em 1em;border:none;min-height:41px}
    #reply:hover{filter:brightness(1.15)}
    #play{position:absolute;inset:0;margin:auto;width:max-content;height:max-content}
    #hud[data-mode=native] .comments,#hud[data-mode=page] :is(.brand,.comments,.stat,#mute,#reply,#play),
    #hud[data-mode=hidden],[hidden]{display:none!important}
    #hud[data-mode=native] #reply{bottom:calc(clamp(200px,46dvh,610px) + 21px)}
    #hud[data-mode=page]{background:none}
    #hud[data-mode=page] .bar{top:60px}
    #hud[data-mode=page] #page{padding:.5em 1em;aspect-ratio:auto}
    @media(max-width:355px){.bar,.actions{gap:4px}.brand,.stat{padding:.4em .54em}.brand canvas{display:none}}
    @media(max-height:460px){.line:nth-last-child(n+3){display:none}.comments{max-height:33dvh}}
  `;
  const icon = d => '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="'+d+'"/></svg>';
  const eyes=icon("M2 12Q12 -3 22 12Q12 27 2 12ZM15 12a3 3 0 1 1 -6 0a3 3 0 1 1 6 0");
  const mute=icon("M3 9H7L12 5V19L7 15H3ZM17 10L22 15M17 15L22 10");
  const hear=icon("M3 9H7L12 5V19L7 15H3ZM16 9Q19 12 16 15M19 6Q25 12 19 18");
  const pageIcon=icon("M14 4H20V10M20 4L11 13M10 5H4V20H19V14");
  const replyIcon=icon("M3 5H21V17H10L5 21V17H3ZM8 10H16");

  function mount(site) {
    const { color } = labels[site];
    const host=document.createElement("div");
    host.id="rax-live-wall";
    const shadow=host.attachShadow({mode:"open"});
    // Static markup only. Chat and viewer data are always plain text.
    const style=document.createElement("style");
    style.textContent=styleText;
    document.head.append(style);
    const shell=document.createElement("style");
    shell.textContent=ui;
    shadow.append(shell);
    const hud=document.createElement("div");
    hud.id="hud";
    hud.style.setProperty("--ink",color);
    hud.innerHTML='<div class="bar"><div class="brand"></div><div class="stat">'+eyes+
      '<span>—</span></div><div class="actions"><button class="icon" id="mute">'+mute+
      '</button><button class="icon" id="page">'+pageIcon+'</button></div></div>'+
      '<div class="comments"></div><button id="reply">'+replyIcon+'<span>Reply</span></button>'+
      '<button id="play" hidden>Play</button>';
    shadow.append(hud);
    document.documentElement.append(host);
    const $=s=>one(hud,s);
    $(".brand").append(logo(site),document.createTextNode(site));
    const describe=(node,theLabel)=>{
      node.title=theLabel;node.setAttribute("aria-label",theLabel);
    };
    describe($("#mute"),"Listen to "+site);
    describe($("#page"),"Open the "+site+" page");
    const flags=new Map();
    const flag=(el,k)=>{
      if (!el) return;
      flags.set(el,k);
      el.setAttribute("data-rax-"+k,"");
    };
    const clear=()=>{
      for (const [el,k] of flags) el.removeAttribute("data-rax-"+k);
      flags.clear();
    };
    function lift(el,k) {
      for(let p=el.parentElement;p && p!==document.body;p=p.parentElement) flag(p,"parent");
      flag(el,k);
    }
    let mode="wall",current=null,native=null,previous="",muted=true,lastCount=0,closed=false;
    const same=()=>{
      const url=new URL(location.href);
      return url.origin===initial.origin && url.pathname.replace(/\/$/,"")===initial.pathname.replace(/\/$/,"") &&
        (site!=="YouTube" || url.searchParams.get("v")===initial.searchParams.get("v"));
    };
    function reset() {clear();native=current=null;}
    function setMode(value) {
      mode=value;
      reset();
      refresh();
    }
    const listen=(m,_,send)=>{
      if(m.type==="wall-check" && !closed && same()) send(site);
    };
    chrome.runtime.onMessage.addListener(listen);
    function dispose() {
      if (closed) return;
      closed=true;
      clearInterval(timer);
      clear();
      host.remove();style.remove();
      try {chrome.runtime.onMessage.removeListener(listen);} catch {}
    }
    function refresh() {
      if (!same() || !chrome.runtime.id) {dispose();return;}
      const video=all(document,"video").filter(v=>v.videoWidth && v.videoHeight && !v.ended)
        .sort((a,b)=>b.videoWidth*b.videoHeight-a.videoWidth*a.videoHeight)[0];
      const dialog=one(document,'dialog[open],[role="dialog"][aria-modal="true"]');
      if (dialog?.getClientRects().length || document.fullscreenElement) {
        reset();hud.dataset.mode="hidden";return;
      }
      const page=mode==="page" || !video;
      hud.dataset.mode=page ? "page" : mode;
      const toggle=$("#page");
      if (page!==toggle.classList.contains("back")) {
        toggle.classList.toggle("back",page);
        if (page) toggle.textContent="raX";
        else toggle.innerHTML=pageIcon;
        describe(toggle,page ? "Back to raX" : "Open the "+site+" page");
      }
      if (page) {
        reset();
        toggle.hidden=!video;
        return;
      }
      toggle.hidden=false;
      const {panel,rows}=read(site);
      if (mode==="native" && !panel) {setMode("page");return;}
      const needed=mode==="native" ? panel : null;
      if (video!==current || native!==needed) {
        reset();
        current=video;
        flag(document.documentElement,"view");
        lift(video,"video");
        native=needed;
        if (native) lift(native,"native");
      }
      $("#play").hidden=!video.paused || mode==="native";
      const label=mode==="native"?"Close chat":"Reply";
      if ($("#reply span").textContent!==label) $("#reply span").textContent=label;
      if (Date.now()-lastCount>2400) {
        lastCount=Date.now();
        const n=count(site);
        $(".stat span").textContent=n||"—";
        describe($(".stat"),n ? n+" watching" : "Live viewer count unavailable");
      }
      const plain=rows.map(([name,words])=>[clean(name).slice(0,40),clean(words).slice(0,180)])
        .filter(([name,words])=>name && words);
      const next=JSON.stringify(plain);
      if (previous===next) return;
      previous=next;
      const fragment=document.createDocumentFragment();
      for (const [name,words] of plain) {
        const row=document.createElement("div"),author=document.createElement("bdi");
        row.className="line";
        author.textContent=name;row.dir="auto";
        row.append(author,document.createTextNode(words));
        fragment.append(row);
      }
      $(".comments").replaceChildren(fragment);
    }
    $("#reply").onclick=()=>{
      if (mode==="native") {setMode("wall");return;}
      const {panel,editor}=read(site);
      // Never clone, type into, send or simulate an action on the composer.
      // When the channel has hidden chat or requires login, use its page.
      const canOpen=panel && !panel.contains(current) && panel.getClientRects().length &&
        (editor || site==="YouTube" || site==="Twitch");
      setMode(canOpen?"native":"page");
      if (editor && !editor.closest('[aria-disabled="true"]')) editor.focus({preventScroll:true});
    };
    $("#page").onclick=()=>setMode(mode==="page"?"wall":"page");
    $("#play").onclick=()=>current?.play().catch(()=>setMode("page"));
    $("#mute").onclick=async()=>{
      const result=await chrome.runtime.sendMessage({type:"monitor-audio",mute:!muted}).catch(()=>null);
      if (typeof result!=="boolean") return;
      muted=result;
      if (!muted && current) current.muted=false;
      $("#mute").innerHTML=muted ? mute : hear;
      describe($("#mute"),(muted?"Listen to ":"Mute ")+site);
    };
    const timer=setInterval(refresh,800);
    refresh();
  }
})();
