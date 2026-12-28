import { displayHost, lock } from "./bar.mjs";

// The public entry page has no artwork, third-party content or identifying data.
export function landing(host) {
  displayHost(host);
  return `<!doctype html>
<html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<meta name="robots" content="noindex,nofollow,noarchive,noimageindex">
<meta name="referrer" content="no-referrer">
<title>Private preview · Aesthetic.Computer</title>
<script src="/_preview/open.js"></script>
<style>
*{box-sizing:border-box}
body{margin:0;color:#311628;font:16px/1.5 system-ui,sans-serif;background:#fff8fa;
background-image:radial-gradient(#ebdbe3 .85px,transparent .85px);background-size:16px 16px;
min-height:100svh;padding:22px;display:grid;place-items:center}
main{width:min(100%,530px);min-width:0;text-align:center;background:#fffdfa;
border:1px solid #542139;box-shadow:5px 5px #512037}
header{display:flex;align-items:center;justify-content:space-between;gap:10px;padding:13px 19px;
color:#521837;background:#ffe0ef;font-size:14px;line-height:1.5;border-bottom:1px solid #542139}
header strong{font-weight:650;letter-spacing:-.03em}
section{padding:clamp(30px,6vw,48px) 16px 38px}
h1{font:normal clamp(29px,7.8vw,52px)/1.14 Georgia,serif;letter-spacing:-.046em;margin:4px 0 26px;
overflow-wrap:anywhere}
p{margin:0}
#hint{color:#69505d;font-size:14px;max-width:34ch;text-wrap:balance;margin:21px auto 0}
button{appearance:none;font:600 16px/1.3 system-ui,sans-serif;border:none;min-height:48px;
background:#712048;color:white;border-radius:25px;padding:12px 26px;cursor:pointer}
button:focus-visible{outline:3px solid #712048;outline-offset:4px}
button:hover{background:#491630}
button[disabled]{opacity:.72;cursor:wait}
</style></head>
<body><main><header><strong>Aesthetic.Computer</strong>${lock}</header>
<section><p id="intro">Private preview</p><h1>${host}</h1>
<button type="button" hidden>Open preview</button>
<p role="status" id="hint">Open the invitation from your email.</p>
<noscript>Enable JavaScript to open the preview.</noscript>
</section></main></body></html>`;
}
