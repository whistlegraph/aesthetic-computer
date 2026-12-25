// A WKWebView set up as the Aesthetic app's is, with a log the tests can read.
import SwiftUI
import WebKit

@main struct TouchProbeApp: App {
    @State private var log = "waiting"
    var body: some Scene {
        WindowGroup {
            Page(log: $log).ignoresSafeArea()
                .overlay(alignment: .top) {
                    Text(log).font(.system(size: 5)).opacity(0.02)
                        .allowsHitTesting(false).accessibilityIdentifier("log")
                }
        }
    }
}

struct Page: UIViewRepresentable {
    @Binding var log: String
    func makeCoordinator() -> Relay { Relay(log: $log) }

    func makeUIView(context: Context) -> WKWebView {
        let env = ProcessInfo.processInfo.environment
        let config = WKWebViewConfiguration()
        config.allowsInlineMediaPlayback = true
        config.mediaTypesRequiringUserActionForPlayback = []
        config.userContentController.add(context.coordinator, name: "probe")
        config.userContentController.add(context.coordinator, name: "iOSApp")
        config.userContentController.addUserScript(WKUserScript(source: probe,
            injectionTime: .atDocumentStart, forMainFrameOnly: true))
        if let css = env["PROBE_CSS"] { // Try a style on the live page before changing it.
            config.userContentController.addUserScript(WKUserScript(source:
                "document.head.append(Object.assign(document.createElement('style'), { textContent: `\(css)` }))",
                injectionTime: .atDocumentEnd, forMainFrameOnly: true))
        }
        if let js = env["PROBE_JS"] {
            config.userContentController.addUserScript(WKUserScript(source: js, injectionTime: .atDocumentStart, forMainFrameOnly: true))
        }
        if env["PROBE_120"] == "1" { print("features set:", unlock120(config.preferences)) }
        let view = WKWebView(frame: .zero, configuration: config)
        view.customUserAgent = "Aesthetic"
        view.isInspectable = true
        view.scrollView.contentInsetAdjustmentBehavior = .never
        view.scrollView.delaysContentTouches = false
        view.scrollView.canCancelContentTouches = false
        if env["PROBE_MATRIX"] == "1" { view.loadHTMLString(matrix, baseURL: URL(string: "https://aesthetic.computer")); return view }
        view.load(URLRequest(url: URL(string: env["PROBE_URL"] ?? "https://aesthetic.computer/prompt?nogap=true")!))
        return view
    }
    func updateUIView(_ view: WKWebView, context: Context) {}

    final class Relay: NSObject, WKScriptMessageHandler {
        @Binding var log: String
        init(log: Binding<String>) { _log = log }
        func userContentController(_ c: WKUserContentController, didReceive message: WKScriptMessage) {
            if message.name == "probe", let text = message.body as? String { log = text; print("PROBE", text) }
        }
    }
}

// WebKit holds a page near 60 frames a second unless this feature is off.
func unlock120(_ preferences: WKPreferences) -> Bool {
    let list = NSSelectorFromString("_features"), set = NSSelectorFromString("_setEnabled:forFeature:")
    guard let type = WKPreferences.self as AnyObject?, type.responds(to: list), preferences.responds(to: set),
          let features = type.perform(list)?.takeUnretainedValue() as? [NSObject],
          let near60 = features.first(where: { ($0.value(forKey: "key") as? String) == "PreferPageRenderingUpdatesNear60FPSEnabled" })
    else { return false }
    typealias Setter = @convention(c) (NSObject, Selector, Bool, NSObject) -> Void
    unsafeBitCast(preferences.method(for: set), to: Setter.self)(preferences, set, false, near60)
    return true
}

// Each tap: when the finger landed and lifted, when the editor took or lost
// focus, and when the keyboard moved the viewport, on the page's own clock.
let probe = """
(() => {
  const events = []; let frames = 0, from = performance.now(), fps = 0, worst = 0, last = 0;
  const say = (name, extra) => { events.push([name, Math.round(performance.now()), extra]); events.splice(0, events.length - 14); tell(); };
  const tell = () => webkit.messageHandlers.probe.postMessage(JSON.stringify({
    piece: window.acGetState?.()?.piece, active: document.activeElement?.id || document.activeElement?.tagName,
    inert: !!document.getElementById('ac-prompt-controls')?.inert, fps, worst, game: (c => c && { w: c.width, h: c.height, gpu: c.raxStats?.gpu?.max, pic: c.raxStats?.pictureLevel, render: c.raxStats?.renderMs })(document.querySelector('canvas#game')), vv: Math.round(visualViewport?.height || 0), events }));
  addEventListener('pointerdown', e => say('down', e.target?.id || e.target?.tagName), true);
  addEventListener('pointerup', e => say('up'), true);
  addEventListener('pointercancel', e => say('cancel'), true);
  addEventListener('focusin', e => say('focus', e.target?.id), true);
  addEventListener('focusout', e => say('blur', e.target?.id), true);
  visualViewport?.addEventListener('resize', () => say('viewport', Math.round(visualViewport.height)));
  const tick = now => {
    if (last) worst = Math.max(worst, Math.round(now - last)); last = now; frames++;
    if (now - from >= 1000) { fps = Math.round(frames * 1000 / (now - from)); frames = 0; from = now; tell(); worst = 0; }
    requestAnimationFrame(tick);
  };
  requestAnimationFrame(tick);
})();
"""

// Ways to raise the keyboard from a tap on something else, one row each.
let matrix = """
<!doctype html><meta name=viewport content="width=device-width,initial-scale=1"><style>body{margin:0;touch-action:none;font:16px sans-serif;overflow:hidden;height:100vh}
.z{position:absolute;left:0;width:100%;height:44px;background:#cde;border-bottom:1px solid #000}</style><body><script>
const hid='position:fixed;top:0;left:0;opacity:0;pointer-events:none', one='position:absolute;width:1px;height:1px;font-size:16px;opacity:0', cmd='font-size:16px;width:1px;height:1px;padding:0;border:0';
const box='position:fixed;top:0;left:0;width:1px;height:1px;overflow:clip;clip-path:inset(50%);opacity:0;pointer-events:none';
const rows=[ // name, event, prevent default, tag, field style, form style, box style
 ['direct'],['visible-up','pointerup',0,'input','position:fixed;top:0;right:0;width:80px'],['visible-up-pd','pointerup',1,'input','position:fixed;top:0;right:0;width:80px'],
 ['visible-touchend-pd','touchend',1,'input','position:fixed;top:0;right:0;width:80px'],['hidden-textarea','pointerup',1,'textarea',one,hid],['hidden-input','pointerup',1,'input',cmd,hid],
 ['boxed-input','pointerup',1,'input',cmd,hid,box],['boxed-textarea','pointerup',1,'textarea',one,hid,box],['boxed-touchend','touchend',1,'input',cmd,hid,box],['visible-click','click',0,'input','position:fixed;top:0;right:0;width:80px'],['hidden-click','click',0,'input',cmd,hid]];
rows.forEach(([name,ev,pd,tag,fs,form,b],i)=>{
 const z=document.createElement('div');z.className='z';z.style.top=(120+i*46)+'px';z.textContent=name;document.body.append(z);
 if(!ev){z.innerHTML='<input id=direct style="width:90%;height:36px;font-size:16px">';return}
 const f=document.createElement(tag);f.id=name;f.style.cssText=fs;const F=document.createElement('form');F.style.cssText=form||'';F.append(f);
 if(b){const m=document.createElement('main');m.style.cssText=b;m.append(F);document.body.append(m)}else document.body.append(F);
 if(pd){z.addEventListener('pointerdown',e=>e.preventDefault())}
 z.addEventListener(ev,e=>{if(pd)e.preventDefault();f.focus({preventScroll:true})});
});
const off=document.createElement('div');off.className='z';off.style.cssText='top:60px;background:#fcc';off.textContent='blur';off.addEventListener('pointerup',()=>document.activeElement.blur());document.body.append(off);
</script>
"""
