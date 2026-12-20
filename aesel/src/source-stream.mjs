// Large files stay on disk. Scan a chunk at a time, keeping only the offsets
// of the preceding context. Resume at the first byte the page did not show.
import {createHash} from "node:crypto";
import fs, {statSync} from "node:fs";
import {previewLine,validateWidth} from "./source-ranges.mjs";

const hash = text => createHash("sha256").update(text).digest("hex").slice(0,16);
const stamp = s => hash([s.dev,s.ino,s.size,s.mtimeNs,s.ctimeNs].join("/"));
const chunkSize = 256 * 1024;
// For a skipped chunk remember only its newline count and the offsets needed
// for up to 12 lines of leading context. No text survives a large-file read.
const blocks = new Map();
function summarize(key, bytes, size) {
  let count=0;
  for (let i=bytes.indexOf(10);i!==-1 && i<size;i=bytes.indexOf(10,i+1)) count++;
  const tail=new Uint32Array(Math.min(count,13));
  let pos=size;
  for (let i=tail.length-1;i>=0;i--) tail[i]=pos=bytes.lastIndexOf(10,pos-1);
  if (blocks.size>=2048) blocks.delete(blocks.keys().next().value);
  const block={count,tail};
  blocks.set(key,block);
  return block;
}

export async function streamSource(path, {
  start=1, end=Number.MAX_SAFE_INTEGER, text, context=2, limit=text===undefined?160:6, cursor, width,
}={}, {maxChars=6000,signal}={}) {
  signal?.throwIfAborted();
  const search = text !== undefined;
  validateWidth(width,search,maxChars);
  if (search && (typeof text!=="string" || !text || /[\r\n]/.test(text) || text.length>4096)) throw Error("Supply up to 4096 characters of literal text on one line.");
  if (![start,end,context,limit,maxChars].every(Number.isSafeInteger) || start<1 || end<start || context<0 || context>12 ||
      limit<1 || limit>(search?32:10000) || maxChars<64 || maxChars>64000) throw Error("Invalid source range, context or page limit.");
  const needle = search && Buffer.from(text);
  const file = await fs.promises.open(path,"r");
  try {
    const stat=await file.stat({bigint:true});
    if (!stat.isFile()) throw Error("Choose a regular text file.");
    const size=Number(stat.size);
    const revision=stamp(stat), query=hash(JSON.stringify([start,end,text,context,width]));
    let number=1, begin=0, column=0, through=0;
    if (cursor !== undefined) {
      const parts=typeof cursor==="string" && cursor.length<=128 && cursor.split(".");
      if (parts.length!==6 || parts[0]!==revision || parts[1]!==query) throw Error("Source or query changed. Restart without the cursor.");
      [number,begin,column,through]=parts.slice(2).map(Number);
      if (![number,begin,column,through].every(Number.isSafeInteger) || number<start || number>end || begin<0 || begin>size ||
          column<0 || column>begin || (width && column) || through<0 || through>number+2*context) throw Error("Invalid source cursor.");
    }
    const rows=[], before=[];
    let chars=0, prior=0, hits=0, next, stop=false;
    function more(row, offset = 0) {
      next=[revision,query,row.n,row.begin+offset,row.column+offset,through].join(".");
      stop=true;
    }
    const excerpt=Buffer.allocUnsafe(4*(width || maxChars)+4);
    function emit(row) {
      if (stop) return;
      const {n,begin,end,column}=row;
      const gap=prior && n>prior+1 ? "…\n" : "";
      // Byte positions, since an earlier part of this line may be gigabytes.
      const prefix=gap+n+(column?"@"+column:"")+"\t";
      const room=maxChars-chars-prefix.length;
      if (rows.length && (room<=0 || (!width && !row.contextOnly && end-begin>room*4))) return more(row);
      const length=Math.min(excerpt.length,end-begin);
      if (length && fs.readSync(file.fd,excerpt,0,length,begin)!==length) throw Error("Source changed while reading. Retry.");
      let value=excerpt.toString("utf8",0,length);
      if (length===end-begin && value.endsWith("\r")) value=value.slice(0,-1);
      value=previewLine(value,width);
      // A minified neighbour must not bury a match under pages of context.
      // A line explicitly requested by range is always lossless.
      if (row.contextOnly && value.length>maxChars-32) {
        let take=Math.min(160,maxChars-32);
        if (/[\uD800-\uDBFF]/.test(value[take-1])) take--;
        value=value.slice(0,take)+"…";
      }
      if (rows.length && value.length>room) return more(row);
      if (value.length>room) {
        let take=room;
        if (/[\uD800-\uDBFF]/.test(value[take-1])) take--;
        value=value.slice(0,take);
        more(row,Buffer.byteLength(value));
      }
      rows.push(prefix+value);
      chars+=prefix.length+value.length+1;
      prior=n;
    }
    function line(end,hit) {
      if (number<start) return;
      const row={n:number,begin,end,column,contextOnly:search && hit<0 && !column};
      if (!search) {
        if (rows.length>=limit) return more(row);
        return emit(row);
      }
      if (hit>=0) {
        if (hits++>=limit) return more(before[0] || row);
        through=number+context;
        for (const old of before) emit(old);
        before.length=0;
        if (stop) return;
        if (!column && hit-begin+needle.length>maxChars-32) {
          // Show the match even on a minified line. Start on the first
          // byte of the literal so a UTF-8 code point is never split.
          row.column=hit-begin;
          row.begin=hit;
        }
      }
      if (number<=through) emit(row);
      else if (context) {
        before.push(row);
        if (before.length>context) before.shift();
      }
    }
    function skip(at,{count,tail}) {
      if (!count) return;
      const keep=search ? Math.max(0,Math.min(context,count,number+count-start)) : 0;
      if (keep) {
        if (before.length+keep>context) before.splice(0,before.length+keep-context);
        let n=number+count-keep;
        for (let i=tail.length-keep;i<tail.length;i++) {
          before.push({n:n++,begin:i ? at+tail[i-1]+1 : begin,end:at+tail[i],column:0,contextOnly:true});
        }
      }
      number+=count;
      begin=at+tail[tail.length-1]+1;
    }
    const buffer=Buffer.allocUnsafe(chunkSize+(needle?.length || 1)-1);
    let hit=-1;
    for (let at=begin; !stop && at<size && number<=end; at+=chunkSize) {
      signal?.throwIfAborted();
      const key=revision+"."+at, priorBlock=blocks.get(key);
      if (priorBlock && number+priorBlock.count<start) {
        skip(at,priorBlock);
        continue;
      }
      const length=Math.min(buffer.length,size-at);
      const {bytesRead}=await file.read(buffer,0,length,at);
      if (bytesRead!==length) throw Error("Source changed while reading. Retry.");
      const bytes=buffer.subarray(0,bytesRead);
      if (bytes.includes(0)) throw Error("Choose a text file, not binary data.");
      const scan=Math.min(chunkSize,bytesRead);
      let pos=0;
      // Search the whole chunk once, including the overlap. A literal cannot
      // contain a newline. Skip extra matches in a line we already selected.
      let found=needle ? bytes.indexOf(needle) : -1;
      const noWindow=search && found<0 && hit<0 && !column && number>through;
      if (number<start || noWindow) {
        const block=priorBlock || summarize(key,bytes,scan);
        if (number+block.count<start || noWindow) {
          skip(at,block);
          continue;
        }
      }
      while (pos<scan && number<=end && !stop) {
        const nl=bytes.indexOf(10,pos);
        const complete=nl!==-1 && nl<scan;
        const to=complete ? nl : scan;
        if (found>=0 && found<to) {
          if (hit<0 && number>=start) hit=at+found;
          found=complete ? bytes.indexOf(needle,nl+1) : -1;
        }
        if (!complete) {
          // A range or an already matched long line can be paged before
          // its end. Avoid scanning its entire tail on every continuation.
          if (width && number===end && at+scan-begin>4*width+4) {
            line(at+scan,hit);
            stop=true;
          } else if (!width && number>=start && (!search || hit>=0 || (column && number<=through)) &&
              at+scan-Math.max(begin,hit)>4*maxChars+4) line(at+scan,hit);
          break;
        }
        line(at+nl,hit);
        number++;
        pos=nl+1;
        begin=at+pos;
        hit=-1;
        column=0;
      }
    }
    if (!stop && number<=end && (begin<size || !search)) line(size,hit);
    signal?.throwIfAborted();
    if (revision!==stamp(statSync(path,{bigint:true}))) throw Error("Source changed while reading. Retry.");
    return {revision,text:rows.join("\n"),...(next && {next})};
  } finally { await file.close(); }
}
