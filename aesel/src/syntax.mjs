// Token colors only: never execute source or accept terminal escapes from it.
import {tokenizer} from './source-parser.mjs';
const cache=new Map();
export function syntaxSpans(source) {
  if(cache.has(source))return cache.get(source);
  const spans=[];
  const scan=tokenizer(source,{ecmaVersion:'latest',onComment:(block,text,start,end)=>spans.push({start,end,tone:'muted'})});
  const tokens=[];
  try {
    while(true){
      const t=scan.getToken(),label=t.type.label;if(label==='eof')break;
      tokens.push({start:t.start,end:t.end,label,keyword:Boolean(t.type.keyword)});
    }
  } catch { /* Streaming/incomplete source remains readable. */ }
  // A name is read by its neighbours: a call before `(`, a property after `.`.
  // Literals that are keywords to the parser (true, null, this) read as values.
  const VALUES=new Set(['true','false','null','this']);
  tokens.forEach((t,i)=>{
    const {label}=t,next=tokens[i+1]?.label,before=tokens[i-1]?.label;
    const tone=VALUES.has(label)?'highlight':t.keyword?'prompt'
      :['string','regexp','template','`'].includes(label)?'status'
      :label==='num'?'highlight'
      :label==='name'?(before==='.'&&next!=='('?'prop':next==='('?'call':'soft')
      :['(',')','[',']','{','}',',',';','.','?.',':'].includes(label)?'punct':null;
    if(tone)spans.push({start:t.start,end:t.end,tone});
  });
  spans.sort((a,b)=>a.start-b.start);
  if(cache.size>=32)cache.delete(cache.keys().next().value);
  cache.set(source,spans);return spans;
}
export function syntaxLine(source,spans,start,end,paint){
  let at=start,out='';
  for(const span of spans){
    if(span.end<=start)continue;if(span.start>=end)break;
    const from=Math.max(start,span.start),to=Math.min(end,span.end);
    if(from>at)out+=paint('text',source.slice(at,from));
    out+=paint(span.tone,source.slice(from,to),span);at=to;
  }
  return out+paint('text',source.slice(at,end));
}
