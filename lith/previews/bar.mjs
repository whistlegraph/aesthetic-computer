// Static decoration for a review build only. Never derive the name from a request.
import { readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";

export function displayHost(host) {
  if (
    typeof host !== "string" ||
    host.length > 253 ||
    !/^(?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?\.)+[a-z]{2,63}$/.test(host)
  ) {
    throw new Error("Expected a DNS name without a scheme, port or path");
  }
  return host;
}

export const lock = `<svg aria-hidden="true" focusable="false" width="14" height="16" viewBox="0 0 14 16" style="fill:currentColor;stroke:none;flex:none" shape-rendering="crispEdges"><path fill-rule="evenodd" d="M5 0h4v1h2v2h1v4h2v9H0V7h2V3h1V1h2zM5 2v1H4v4h6V3H9V2zM6 10v3h2v-3z"/></svg>`;

const style = `<style id="ac-preview-style">
#ac-preview {box-sizing:border-box;display:flex;align-items:center;justify-content:center;flex-wrap:wrap;
  column-gap:18px;row-gap:0;position:relative;min-height:38px;padding:0 12px;
  margin:0 calc(-1 * var(--ac-preview-inset,0px));background:#ffe0ef;color:#49152f;
  border-bottom:1px solid #e9b9d0;font:13px/1.4 system-ui,sans-serif;letter-spacing:0;text-align:center}
#ac-preview span {display:flex;align-items:center;justify-content:center;gap:8px;min-height:37px}
#ac-preview b {font:inherit;font-weight:650;overflow-wrap:anywhere}
#ac-preview svg {color:#91225d}
#ac-preview button {margin:0;padding:0 3px;border:0;background:none;min-height:37px;color:inherit;
  font:inherit;cursor:pointer;text-decoration:underline;text-underline-offset:3px}
#ac-preview button[hidden] {display:none}
#ac-preview button:focus-visible {outline:2px solid currentColor;outline-offset:0}
@media(max-width:450px){#ac-preview{column-gap:10px;font-size:12px;padding-inline:5px}
  #ac-preview span{gap:5px}}
@media print{#ac-preview button{display:none}}
</style>`;

export function previewPage(html, host, { invites = false } = {}) {
  displayHost(host);
  if (!html.includes("</head>") || !html.includes("<body>") || html.includes('id="ac-preview"')) {
    throw new Error("Expected an undecorated preview HTML document");
  }
  const script = invites ? '<script defer src="/_preview/controls.js"></script>' : "";
  const logout = invites ? '<button type="button" hidden>Sign out</button>' : "";
  const bar = `<aside id="ac-preview" aria-label="Private preview"><span>${lock}<span style="display:inline;min-height:0">You are previewing <b>${host}</b></span></span>${logout}</aside>`;
  return html.replace("</head>", style + script + "</head>").replace("<body>", "<body>" + bar);
}

export async function addPreviewBar(root, pages, host, options) {
  for (const page of pages) {
    const path = join(root, page);
    await writeFile(path, previewPage(await readFile(path, "utf8"), host, options));
  }
}
