import { services, videoIn, destinations, placements, serviceAt } from "./layout.mjs";

// Only remember the popup IDs and site for this browser session. Never move a
// normal browser window, reuse a signed-out profile or inspect another tab.
const key = id => "tile-" + id;
async function layout() {
  return placements(await chrome.system.display.getInfo().catch(() => []));
}

async function remember(id, site) {
  await chrome.storage.session.set({[key(id)]:site});
}
chrome.tabs.onRemoved.addListener(id => { void chrome.storage.session.remove(key(id)); });

async function handshake(sender, marked) {
  if (sender.frameId !== 0 || !sender.tab || sender.tab.incognito) return;
  const site = serviceAt(sender.url);
  if (!site) return;
  const {id,windowId} = sender.tab;
  const stored = (await chrome.storage.session.get(key(id)))[key(id)];
  if (!marked && stored !== site) return;
  const win = await chrome.windows.get(windowId,{populate:true});
  if (win.tabs?.length !== 1 || win.tabs[0].id !== id || !["popup","app"].includes(win.type)) return;
  if (stored !== site) {
    await remember(id,site);
    const bounds = (await layout())[services.indexOf(site)];
    if (bounds.width) await chrome.windows.update(windowId,{state:"normal"}).then(
      () => chrome.windows.update(windowId,bounds)).catch(()=>{});
  }
  await chrome.tabs.update(id, {muted:true}).catch(()=>{});
  return {site,muted:true};
}

chrome.runtime.onMessage.addListener((m,sender,respond)=>{
  if (m?.type === "wall") {
    handshake(sender,m.marked === true).then(reply=>respond(reply || null),()=>respond(null));
    return true;
  }
  if (m?.type === "monitor-audio" && typeof m.mute === "boolean" && sender.tab && sender.frameId===0) {
    const id=sender.tab.id;
    (async()=>{
      const stored = (await chrome.storage.session.get(key(id)))[key(id)];
      if (!stored || stored !== serviceAt(sender.url)) return;
      const tab = await chrome.tabs.update(id,{muted:m.mute});
      return tab.mutedInfo?.muted;
    })().then(value=>respond(value),()=>respond(null));
    return true;
  }
});

let opening = false;
chrome.action.onClicked.addListener(async current => {
  if (opening || current.incognito) return;
  opening=true;
  try {
    const windows = await layout();
    const urls = destinations(videoIn(current.url));
    const remembered = await chrome.storage.session.get();
    for (let i=0; i<3; i++) {
      const site=services[i];
      const existing = Object.entries(remembered).find(([k,v]) => k.startsWith("tile-") && v === site);
      if (existing) {
        const tab = await chrome.tabs.get(Number(existing[0].slice(5))).catch(()=>null);
        if (tab) {
          // A successful handshake means the original player is still open.
          // Preserve unsent messages, including an editor currently in focus.
          const here = await chrome.tabs.sendMessage(tab.id,{type:"wall-check"}).catch(()=>null);
          const win = await chrome.windows.get(tab.windowId,{populate:true}).catch(()=>null);
          if (here===site && win?.type==="popup" && win.tabs?.length===1) {
            await chrome.windows.update(tab.windowId,{state:"normal"});
            await chrome.windows.update(tab.windowId,{...windows[i],focused:true});
            continue;
          }
        }
      }
      // Register the popup before the first navigation. A redirect from
      // YouTube's live channel link can drop the fragment.
      const win = await chrome.windows.create({url:"about:blank",type:"popup",...windows[i]});
      const id = win.tabs[0].id;
      await remember(id,site);
      await chrome.tabs.update(id,{muted:true,url:urls[i]});
    }
  } finally {opening=false;}
});
