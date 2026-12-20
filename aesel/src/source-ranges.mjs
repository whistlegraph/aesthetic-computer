// A short preview replaces a pipeline of line selection and column clipping.
// Leave line reads lossless by default. Count Unicode code points, never bytes.
import {createHash} from "node:crypto";
import {statSync} from "node:fs";

export const previewWidth = {type:"integer",minimum:1,maximum:2000,description:"Optional preview characters per line. … marks a clipped tail."};
export const extraRanges = {
  type:"array",minItems:1,maxItems:3,description:"Additional inclusive ranges. Inherit file and width when omitted.",
  items:{type:"object",properties:{
    file:{type:"string"},start:{type:"integer",minimum:1},end:{type:"integer",minimum:1},
    width:{type:"integer",minimum:1,maximum:2000},
  },required:["start","end"],additionalProperties:false},
};

export function validateWidth(width, search, maxChars) {
  if (width===undefined) return;
  if (search) throw Error("Use width with line ranges. Literal matches always remain visible.");
  if (!Number.isSafeInteger(width) || width<1 || width>previewWidth.maximum || width*2+32>maxChars)
    throw Error("Use a preview width of 1–2000 characters that fits the page.");
}

export function previewLine(line,width) {
  if (width===undefined || line.length<=width) return line;
  let end=0;
  for (let i=0; i<width && end<line.length; i++) end+=line.codePointAt(end)>0xffff ? 2 : 1;
  return end<line.length ? line.slice(0,end)+"…" : line;
}

// Both the synchronous library and the streaming MCP server drive this same
// iterator. Resolve every path through the caller's policy up front. Bind
// continuations to the entire request, including files on earlier pages.
export function* rangePages(resolve, args, maxChars) {
  const {file,start,end,width,also,cursor}=args;
  if (!Array.isArray(also) || !also.length || also.length>extraRanges.maxItems ||
      args.text!==undefined || args.context!==undefined || args.limit!==undefined)
    throw Error("Use also with up to three additional line ranges and no search arguments.");
  const ranges=[], paths=new Map();
  for (const row of [{file,start,end,width},...also]) {
    if (!row || !Number.isSafeInteger(row.start) || !Number.isSafeInteger(row.end) ||
        row.start<1 || row.end<row.start) throw Error("Use positive, inclusive start and end lines for each range.");
    const name=row.file===undefined ? file : row.file;
    if (typeof name!=="string" || !name.trim() || /[\x00-\x1f\x7f]/.test(name)) throw Error("Supply a file for each range.");
    const columns=row.width===undefined ? width : row.width;
    validateWidth(columns,false,maxChars);
    if (!paths.has(name)) paths.set(name,resolve(name));
    const path=paths.get(name), prior=ranges.at(-1);
    if (prior && prior.file===name && prior.width===columns && row.start<=prior.end+1 && prior.start<=row.end+1) {
      prior.start=Math.min(prior.start,row.start);
      prior.end=Math.max(prior.end,row.end);
    } else ranges.push({file:name,path,start:row.start,end:row.end,width:columns});
  }
  function stamp() {
    const versions=Array.from(paths.values(),path=>{
      const s=statSync(path,{bigint:true});
      if (!s.isFile()) throw Error("Choose a regular text file.");
      return [s.dev,s.ino,s.size,s.mtimeNs,s.ctimeNs].join("/");
    });
    return createHash("sha256").update(JSON.stringify([ranges,versions])).digest("hex").slice(0,16);
  }
  const revision=stamp();
  let index=0, inner;
  if (cursor!==undefined) {
    const match=typeof cursor==="string" && cursor.length<=160 && /^([a-f0-9]+)\.(\d+)(?:\.([a-f0-9.]+))?$/.exec(cursor);
    if (!match || match[1]!==revision || Number(match[2])>=ranges.length) throw Error("Source or query changed. Restart without the cursor.");
    index=Number(match[2]);
    inner=match[3];
  }
  let text="", next;
  for (; index<ranges.length; index++) {
    const {file,path,start,end,width}=ranges[index];
    const label=file.length<240 ? file : "range "+(index+1);
    const heading=(text ? "\n" : "")+label+" "+start+"–"+end+"\n";
    const room=maxChars-text.length-heading.length;
    if (room<Math.max(128,(width || 0)*2+32)) { next=revision+"."+index; break; }
    const page=yield {path,args:{start,end,width,cursor:inner},maxChars:room};
    text+=heading+(page.text || "No lines.");
    if (page.next) { next=revision+"."+index+"."+page.next; break; }
    inner=undefined;
  }
  if (revision!==stamp()) throw Error("Source changed while reading. Retry.");
  return {revision,text,...(next && {next})};
}
