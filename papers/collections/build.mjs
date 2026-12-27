// Ordered collections reference published works. Only the manifests in this
// directory set membership and order. The same work can be in many collections.
import { readFileSync, readdirSync, mkdirSync, writeFileSync, existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const pub = join(here, "../../system/public/papers.aesthetic.computer");
const base = "https://papers.aesthetic.computer/platter/collections/";
const json = path => JSON.parse(readFileSync(path, "utf8"));
const validId = /^[a-z0-9]+(?:-[a-z0-9]+)*$/;
const label = (value, field) => {
  if (typeof value !== "string" || !value.trim()) throw new Error("Missing " + field);
  return value.trim();
};
const https = value => {
  const url = new URL(label(value, "URL"));
  if (url.protocol !== "https:" || url.username || url.password) throw new Error("Expected a public HTTPS URL");
  return url.href;
};

function resolve(item, drawings, papers) {
  if (["drawing", "paper", "article"].filter(key => Object.hasOwn(item, key)).length !== 1)
    throw new Error("Use one drawing, paper or article per entry");
  if ("drawing" in item) {
    const d = drawings.get(item.drawing);
    if (!d) throw new Error("Unknown drawing " + item.drawing);
    return {
      id: "drawing:" + d.id, title: d.title, url: https(d.source), image: https(d.medium),
      scan: https(d.max || d.medium.replace("/medium_", "/max_")), alt: label(item.alt, "drawing alt text"),
      date: d.completed,
      ...(item.video !== undefined ? { video: https(item.video) } : {}),
      ...(item.by !== undefined ? { by: label(item.by, "drawing credit") } : {}),
    };
  }
  if ("paper" in item) {
    const p = papers.get(item.paper);
    if (!p) throw new Error("Unknown paper " + item.paper);
    return { id: "paper:" + p.id, title: p.title, url: https(p.url), date: p.date };
  }
  const url = https(item.article);
  return { id: "article:" + url, title: label(item.title, "article title"), url, by: label(item.by, "article credit") };
}

export function compile(sources, drawingRows, paperRows) {
  const drawings = new Map(drawingRows.map(d => [d.id, d]));
  const papers = new Map(paperRows.filter(p => p.kind === "paper").map(p => [p.id, p]));
  const membership = {};
  const collections = Object.entries(sources).map(([id, source]) => {
    if (!validId.test(id)) throw new Error("Invalid collection name " + id);
    const title = label(source.title, "title");
    if (source.highlight && !title.includes(label(source.highlight, "highlight")))
      throw new Error("Highlight must appear in title");
    const by = label(source.by, "curator");
    if (!/^@[a-zA-Z0-9_.-]+$/.test(by)) throw new Error("Expected an AC handle");
    if (source.sack !== undefined && (typeof source.sack !== "string" || !/^[a-zA-Z0-9]{1,12}$/.test(source.sack)))
      throw new Error("Invalid sack code");
    if (!Array.isArray(source.groups) || !source.groups.length) throw new Error(id + " has no groups");
    const seen = new Set();
    const urls = new Set();
    const groups = source.groups.map((group, g) => {
      if (!Array.isArray(group.items) || !group.items.length) throw new Error(id + " has an empty group");
      const items = group.items.map(item => {
        const work = resolve(item, drawings, papers);
        if (seen.has(work.id) || urls.has(work.url)) throw new Error("Duplicate in " + id + ": " + work.id);
        seen.add(work.id);
        urls.add(work.url);
        const position = seen.size;
        (membership[work.id] ??= []).push({ collection: id, group: g + 1, position });
        return { position, ...work };
      });
      return { title: group.title, items };
    });
    return { id, title, by, highlight: source.highlight, note: source.note, sack: source.sack, url: base + id + "/", groups };
  });
  return { collections, membership };
}

const esc = s => String(s).replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;").replaceAll('"', "&quot;");
const works = c => c.groups.flatMap(g => g.items);
const address = id => "https://aesthetic.computer/collection" + (id ? "~" + id : "");
const author = by => `<a href="https://aesthetic.computer/${esc(by)}">${esc(by)}</a>`;
const artistArchive = "https://papers.aesthetic.computer/platter/jeffrey/drawings/";

export function itemList(c) {
  const items = works(c);
  return {
    "@context": "https://schema.org", "@type": "ItemList", name: c.title, url: c.url,
    numberOfItems: items.length,
    itemListElement: items.map(item => ({
      "@type": "ListItem", position: item.position, name: item.title, url: item.url,
    })),
  };
}

function page({ title, url, body, image, list }) {
  return `<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>${esc(title)} · Platter</title>
  <link rel="canonical" href="${esc(url)}">
  <link rel="stylesheet" href="${list ? "../" : "./"}style.css">
  <meta name="referrer" content="no-referrer">
  ${image ? `<meta property="og:image" content="${esc(image.image)}">
  <meta property="og:image:alt" content="${esc(image.alt)}">` : ""}
  ${list ? `<script type="application/ld+json">${JSON.stringify(list).replaceAll("<", "\\u003c")}</script>` : ""}
</head>
<body>
${body}
</body>
</html>
`.replace(/^ +$/gm, "").replace(/\n\n+/g, "\n");
}

function entry(item) {
  const link = `<a href="${esc(item.url)}">${esc(item.title)} <span aria-hidden="true">↗</span></a>`;
  if (!item.image) return `      <li class="reading" id="item-${item.position}">
        ${link}<small>${esc(item.by || item.date || "")}</small>
      </li>`;
  return `      <li id="drawing-${esc(item.id.split(":")[1])}">
        <figure>
          <a class="scan" href="${esc(item.scan)}" aria-label="Full scan of ${esc(item.title)}">
            <img src="${esc(item.image)}" alt="${esc(item.alt)}">
          </a>
          <figcaption>
            ${link}
            ${item.video ? `<a class="video" href="${esc(item.video)}" aria-label="Watch the making of ${esc(item.title)}">Watch <span aria-hidden="true">↗</span></a>` : ""}
            ${item.by ? `<small>${esc(item.by)}</small>` : ""}
          </figcaption>
        </figure>
      </li>`;
}

export function render(c) {
  const items = works(c);
  const image = items.find(item => item.image);
  const groups = c.groups.map((group, i) => {
    const heading = group.title ? `<h2 id="group-${i + 1}">${esc(group.title)}</h2>` : "";
    return `    ${heading}
    <ol start="${group.items[0].position}"${heading ? ` aria-labelledby="group-${i+1}"` : ""}>
${group.items.map(entry).join("\n")}
    </ol>`;
  });
  return page({ title: c.title, url: c.url, image, list: itemList(c), body: `  <header>
    <a href="${base}">Platter collections</a>
    <span>${author(c.by)}${c.note ? " · " + esc(c.note) : ""}</span>
  </header>
  <main>
    <h1>${c.highlight ? esc(c.title).replace(esc(c.highlight), () => `<mark>${esc(c.highlight)}</mark>`) : esc(c.title)}</h1>
${groups.join("\n")}
  </main>
  <footer>
    ${image ? `<a href="${artistArchive}">Jeffrey’s drawings</a>` : '<a href="https://papers.aesthetic.computer/">Papers</a>'}
    ${c.sack ? `<a href="https://aesthetic.computer/sack~${esc(c.sack)}">Sack · ${esc(c.sack)}</a>` : ""}
    <a href="${address(c.id)}">collection ${esc(c.id)}</a>
  </footer>` });
}

function listing(collections) {
  const rows = collections.map(c => {
    const items = works(c);
    const images = items.filter(item => item.image);
    const previews = images.slice(0, 4).map(img => `<img src="${esc(img.image)}" alt="">`).join("");
    const text = items.slice(0, 6).map(item => esc(item.title)).join(" · ") + (items.length > 6 ? " …" : "");
    const noun = images.length === items.length ? "drawing" : images.length ? "item" : "reading";
    return `    <li><a href="./${c.id}/">
      ${previews ? `<div class="strip">${previews}</div>` : ""}
      <strong>${esc(c.title)}</strong>
      <small>${esc(c.by)} · ${items.length} ${noun}${items.length === 1 ? "" : "s"}</small>
      <span>${text}</span>
    </a></li>`;
  });
  return page({ title: "Collections", url: base, body: `  <header>
    <a href="https://papers.aesthetic.computer/platter">Platter</a>
    <a href="./manifest.json">Index JSON</a>
  </header>
  <main>
    <h1>Collections</h1>
    <ul class="catalog">
${rows.join("\n")}
    </ul>
  </main>` });
}

export function build({ check = false } = {}) {
  const sources = Object.create(null);
  for (const name of readdirSync(here).filter(name => name.endsWith(".json")).sort()) {
    const id = name.slice(0, -5);
    if (!validId.test(id)) throw new Error("Invalid collection filename: " + name);
    sources[id] = json(join(here, name));
  }
  const { collections, membership } = compile(sources,
    json(join(pub, "platter/jeffrey/drawings/manifest.json")).rows,
    json(join(pub, "nmsearch/local.json")).items);
  const output = join(pub, "platter/collections");
  const pages = new Map([
    ["manifest.json", JSON.stringify({ collections, membership }, null, 2) + "\n"],
    ["index.html", listing(collections)],
    ...collections.map(c => [c.id + "/index.html", render(c)]),
  ]);
  for (const file of existsSync(output) ? readdirSync(output, { withFileTypes: true }) : []) {
    if (file.isDirectory() && !pages.has(file.name + "/index.html"))
      throw new Error("Unlisted collection directory: " + file.name);
  }
  for (const [file, data] of pages) {
    const path = join(output, file);
    if (existsSync(path) && readFileSync(path, "utf8") === data) continue;
    if (check) throw new Error("Stale Platter page " + file + ". Run node papers/collections/build.mjs");
    mkdirSync(dirname(path), { recursive: true });
    writeFileSync(path, data);
  }
  console.log("Platter collections: " + collections.length + " lists, " + Object.keys(membership).length + " works");
}

if (process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url)
  build({ check: process.argv.includes("--check") });
