// Process-local source snapshots. No shell, background crawl or disk index.
// Callers own path policy. The in-memory API also works on a worker's exact
// allowlist without granting the worker access to the filesystem.
import {createHash} from "node:crypto";
import fs, {statSync, readFileSync} from "node:fs";
import {previewWidth, previewLine, validateWidth, extraRanges, rangePages} from "./source-ranges.mjs";

export const MAX_SOURCE_BYTES = 8 * 1024 * 1024;
const MAX_CACHED_BYTES = 24 * 1024 * 1024;
const MAX_FILES = 24;
const PAGE_CHARS = 6000;
const digest = text => createHash("sha256").update(text).digest("hex").slice(0,16);
const pages = new WeakMap();
const lastPage = new WeakMap();

// Only the caller that has just seen this exact, unfinished page twice
// gets a checkpoint. Clear on progress or a deliberate further read. Store
// the fingerprint on the connection, never in history or analytics.
export function sourceReply(owner, value, file, now = Date.now()) {
  const match = value.length > 512 && /\n… repeat with cursor ([0-9a-f.-]+)$/.exec(value);
  if (!match) { lastPage.delete(owner); return value; }
  const fingerprint = digest(String(file || "")+"\0"+value);
  const prior = lastPage.get(owner);
  const count = prior?.fingerprint === fingerprint && now - prior.at < 30000 ? prior.count + 1 : 1;
  if (count >= 3) {
    lastPage.delete(owner);
    return "Same unfinished page read twice. Narrow the range or continue with cursor "+match[1]+". Repeat once for the same text.";
  }
  lastPage.set(owner,{fingerprint, count, at:now});
  return value;
}

// Offsets, not an array of every line's text. Literal search can jump directly
// to a match near EOF with indexOf and a binary search for the line number.
export function indexSource(source) {
  if (typeof source !== "string") throw TypeError("Expected source text.");
  let starts = new Uint32Array(Math.max(16, Math.ceil(source.length / 48)));
  let length = 1;
  for (let i=source.indexOf("\n"); i!==-1; i=source.indexOf("\n",i+1)) {
    if (length === starts.length) {
      const more = new Uint32Array(length * 2);
      more.set(starts);
      starts = more;
    }
    starts[length++] = i+1;
  }
  let revision;
  function line(n) {
    const start = starts[n-1];
    const end = n < length ? starts[n]-1 : source.length;
    return source.slice(start, source.charCodeAt(end-1) === 13 ? end-1 : end);
  }
  function lineAt(offset, lo=0, hi=length) {
    while (lo+1 < hi) {
      const mid = (lo+hi) >>> 1;
      if (starts[mid] <= offset) lo = mid;
      else hi = mid;
    }
    return lo+1;
  }
  function *matches(text, from=1, to=length) {
    let lo = from-1;
    while (lo < to) {
      const offset = source.indexOf(text,starts[lo]);
      if (offset < 0 || (to < length && offset >= starts[to])) return;
      lo = lineAt(offset,lo,to);
      yield lo;
    }
  }
  return {source, length, line, lineAt, lineOffset:n=>starts[n-1], matches, bytes:source.length*2+starts.byteLength,
    get revision() { return revision ??= digest(source); }};
}

function same(a,b) {
  return a.dev===b.dev && a.ino===b.ino && a.size===b.size && a.mtimeNs===b.mtimeNs && a.ctimeNs===b.ctimeNs;
}

export function createSourceCache({maxBytes=MAX_CACHED_BYTES, maxFiles=MAX_FILES}={}) {
  const entries = new Map();
  let bytes = 0;
  function drop(path) {
    bytes -= entries.get(path).doc.bytes;
    entries.delete(path);
  }
  return {
    clear() { entries.clear(); bytes=0; },
    get size() { return entries.size; },
    get bytes() { return bytes; },
    read(path) {
      const stat = statSync(path,{bigint:true});
      if (!stat.isFile()) throw Error("Choose a regular text file.");
      if (stat.size > MAX_SOURCE_BYTES) throw Object.assign(Error("Source exceeds 8 MiB. Use a streaming search."),{code:"SOURCE_TOO_LARGE"});
      const prior = entries.get(path);
      if (prior && same(stat,prior.stat)) {
        entries.delete(path);
        entries.set(path,prior);
        return prior.doc;
      }
      if (prior) drop(path);
      const fd = fs.openSync(path,"r");
      let source;
      try {
        if (!same(stat,fs.fstatSync(fd,{bigint:true}))) throw Error("Source changed while opening. Retry.");
        source = readFileSync(fd,"utf8");
        if (!same(stat,fs.fstatSync(fd,{bigint:true}))) throw Error("Source changed while reading. Retry.");
      } finally { fs.closeSync(fd); }
      if (source.includes("\0")) throw Error("Choose a text file, not binary data.");
      const doc = indexSource(source);
      if (doc.bytes <= maxBytes && maxFiles > 0) {
        while (entries.size && (entries.size >= maxFiles || bytes+doc.bytes > maxBytes)) drop(entries.keys().next().value);
        entries.set(path,{stat,doc});
        bytes += doc.bytes;
      }
      return doc;
    },
  };
}

export const sources = createSourceCache();
export function readRanges(resolve, args) {
  const pages=rangePages(resolve,args,PAGE_CHARS);
  let step=pages.next();
  while (!step.done) {
    const {path,args,maxChars}=step.value;
    step=pages.next(sourcePage(sources.read(path),args,{maxChars}));
  }
  return step.value;
}

export async function readRangesAsync(resolve, args, {signal}={}) {
  signal?.throwIfAborted();
  const pages=rangePages(resolve,args,PAGE_CHARS);
  let step=pages.next();
  while (!step.done) {
    const {path,args,maxChars}=step.value;
    step=pages.next(await filePage(path,args,{maxChars,signal}));
  }
  return step.value;
}

export async function filePage(path, args, options = {}) {
  options.signal?.throwIfAborted();
  try { return sourcePage(sources.read(path), args, options); }
  catch (error) {
    if (error.code !== "SOURCE_TOO_LARGE") throw error;
    const {streamSource} = await import("./source-stream.mjs");
    return streamSource(path, args, options);
  }
}
const integer = (n,lo,hi) => Number.isSafeInteger(n) && n>=lo && n<=hi;

// A cursor is tied to both the source revision and the requested range.
// The next line and column also cover a single line longer than a page.
export function sourcePage(doc, {start=1, end=doc.length, text, context=2, limit=text===undefined?160:6, cursor, width}={},
  {maxChars=PAGE_CHARS, numbered=true}={}) {
  const search = text !== undefined;
  if (search && (typeof text!=="string" || !text || text.length>4096 || /[\r\n]/.test(text))) throw Error("Supply up to 4096 characters of literal text on one line.");
  if (!integer(start,1,Number.MAX_SAFE_INTEGER) || !integer(end,1,Number.MAX_SAFE_INTEGER) || (end < start && start <= doc.length))
    throw Error("Use a positive, inclusive line range.");
  if (!integer(context,0,12) || !integer(limit,1,search?32:10000)) throw Error("Use context 0–12 and limit 1–32 for matches or 1–10000 for lines.");
  if (!integer(maxChars,64,64000)) throw Error("Invalid source page size.");
  validateWidth(width,search,maxChars);
  const last = Math.min(doc.length - (search && doc.source.endsWith("\n") ? 1 : 0),end);
  const revision = doc.revision;
  const query = () => digest(JSON.stringify([start,end,text,context,numbered,width])).slice(0,10);
  let from = start, column = 0;
  if (cursor !== undefined) {
    const parts = typeof cursor === "string" && cursor.length <= 80 && cursor.split(".");
    if (parts.length!==4 || parts[0]!==revision || parts[1]!==query()) throw Error("Source or query changed. Restart without the cursor.");
    from = Number(parts[2]); column = Number(parts[3]);
    if (!integer(from,start,last) || !integer(column,0,width ? 0 : doc.line(from).length)) throw Error("Invalid source cursor.");
  }
  // Cache a few exact pages. The outer file cache still checks the current
  // inode and nanosecond timestamps before giving out this snapshot.
  const key = (!search || text.length<=256) && maxChars<=PAGE_CHARS
    ? JSON.stringify([start,end,text,context,limit,from,column,maxChars,numbered,width]) : null;
  const recent = pages.get(doc);
  if (key && recent?.has(key)) return recent.get(key);
  const rows = [];
  let count = 0, prior = 0, chars = 0;
  function page(next) {
    const result=Object.freeze({revision, text:rows.join("\n"), ...(next && {next})});
    if (key) {
      const cache = recent || new Map();
      if (cache.size >= 8) cache.delete(cache.keys().next().value);
      cache.set(key,result);
      if (!recent) pages.set(doc,cache);
    }
    return result;
  }
  const more = (n,col) => page([revision,query(),n,col].join("."));
  const hits = search ? doc.matches(text,Math.max(start,from-context),last) : [from];
  for (const hit of hits) {
    const first = search ? Math.max(from, hit-context) : from;
    const through = search ? Math.min(last,hit+context) : last;
    if (first > through) continue;
    if (search && ++count > limit) return more(first,0);
    const gap = prior && first>prior+1;
    for (let n=first;n<=through;n++) {
      if (!search && ++count>limit) return more(n,column);
      const separator = gap && n===first ? "…\n" : "";
      let line = previewLine(doc.line(n),width);
      // A minified line can be megabytes long. Put the literal on the first
      // page and name its column. Explicit line reads remain lossless.
      if (search && numbered && !column && line.length>maxChars-32) {
        const pos=line.indexOf(text);
        if (pos>=0) {
          column=Math.max(0,pos-Math.min(120,Math.floor(maxChars/4)));
          if (column && /[\uDC00-\uDFFF]/.test(line[column])) column--;
        } else {
          let take=Math.min(160,maxChars-32);
          if (/[\uD800-\uDBFF]/.test(line[take-1])) take--;
          line=line.slice(0,take)+"…";
        }
      }
      const prefix = numbered ? n+(column?":"+String(column+1):"")+"\t" : "";
      const room = maxChars-chars-separator.length-prefix.length;
      // Prefer full lines. Split only if a single line cannot fit on a page.
      if (rows.length && line.length-column>room) return more(n,column);
      let stop = Math.min(line.length,column+room);
      if (stop<line.length && /[\uD800-\uDBFF]/.test(line[stop-1])) stop--;
      const row = separator+prefix+line.slice(column,stop);
      rows.push(row);
      chars += row.length+1;
      if (stop<line.length) return more(n,stop);
      column=0;
      prior=n;
    }
    from = through+1;
  }
  return page();
}

export function pageText(page, {showRevision=true}={}) {
  const head = showRevision === true ? "rev "+page.revision+"\n" : "";
  return head + (page.text || (page.next ? "" : "No matches.")) +
    (showRevision === "tail" ? "\nrev "+page.revision : "") +
    (page.next ? "\n… repeat with cursor "+page.next : "");
}

export const sourceTool = {
  name:"ac_source",
  description:"Fast local source. Read numbered lines (start/end inclusive) or find literal text with nearby lines. Continue with the same arguments plus cursor. Recheck after edits.",
  inputSchema:{type:"object",properties:{
    file:{type:"string"},text:{type:"string",minLength:1,maxLength:4096},start:{type:"integer",minimum:1},end:{type:"integer",minimum:1},
    context:{type:"integer",minimum:0,maximum:12},limit:{type:"integer",minimum:1,maximum:32,description:"Match count for text searches."},
    cursor:{type:"string"},width:previewWidth,also:extraRanges,
  },required:["file"],additionalProperties:false},
};
