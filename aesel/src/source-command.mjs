import {navigateSource, readSourceAsync} from "./tools.mjs";
import {stripVTControlCharacters} from "node:util";

const printable = text => stripVTControlCharacters(text).replace(/[\x00-\x08\x0b-\x1f\x7f-\x9f]/g,"�");

// The continuation belongs to this terminal. Keep no source in the command
// state and go back through path and revision checks on every page.
export async function sourceCommand(cwd, text, previous, {signal}={}) {
  signal?.throwIfAborted();
  const input=text.trim();
  const preview=/^--width\s+(\d+)\s+/.exec(input);
  if (!preview && /^--width(?:\s|$)/.test(input)) throw Error("/source --width 240 FILE #start-end");
  const match = /^(?:--(outline|symbol|references)\s+)?(?:"([^"]+)"|(\S+))(?:\s+([\s\S]+))?$/.exec(input.slice(preview?.[0].length || 0));
  const mode=match?.[1], file = match?.[2] || match?.[3], spec = match?.[4];
  if (!file) throw Error("/source FILE [literal text | #start-end] · /source --outline|--symbol|--references FILE [name] · /source more");
  const ranges = /^#\d+(?:-\d+)?(?:,\d+(?:-\d+)?)*$/.test(spec) ? spec.slice(1).split(",").map(pair=>{
    const [start,end=start]=pair.split("-").map(Number);
    return {start,end};
  }) : [];
  if (preview && (mode || (spec && !ranges.length))) throw Error("Use --width with line ranges.");
  const more = input === "more";
  if (more && !previous) throw Error("No pending source page.");
  const args = more ? previous : mode ? {file,mode,text:spec || ""} :
    {file, ...(preview && {width:Number(preview[1])}), ...(ranges.length ? ranges[0] : spec && {text:spec}),
      ...(ranges.length>1 && {also:ranges.slice(1)})};
  if (args.mode) {
    const result=navigateSource(cwd,args);
    const cursor=/\n… repeat with cursor ([0-9a-f.-]+)$/.exec(result);
    return {text:printable(cursor ? result.slice(0,cursor.index)+"\n… /source more" : result),
      next:cursor ? {...args,cursor:cursor[1]} : null};
  }
  const page = await readSourceAsync(cwd, args, {signal});
  const body = page.text || (page.next ? "" : "No matching lines.");
  return {
    text: printable(args.file + " · rev " + page.revision + "\n" + body) + (page.next ? "\n… /source more" : ""),
    next: page.next ? { ...args, cursor: page.next } : null,
  };
}
