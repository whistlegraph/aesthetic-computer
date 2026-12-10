import { HOSTED_MODEL_INFO, OPEN_MODEL_INFO, OPENAI_MODEL_INFO } from './open-models.mjs';
import { curation } from './curation.mjs';
import {spawn} from 'node:child_process';
import {createInterface} from 'node:readline';
import {BACKENDS,hostedModel} from './backends.mjs';

// Read the signed-in CLI's catalog without starting a thread or inference turn.
export function codexModels({command='codex',args=['app-server','--listen','stdio://'],cwd=process.cwd()}={}) {
  return new Promise((resolve,reject)=>{
    const child=spawn(command,args,{cwd,stdio:['pipe','pipe','ignore']});
    const models=[]; let done=false;
    const finish=(error)=>{if(done)return;done=true;clearTimeout(timer);child.kill();error?reject(error):resolve(models);};
    const timer=setTimeout(()=>finish(new Error('Codex model list timed out')),8000);
    const send=value=>child.stdin.write(JSON.stringify(value)+'\n');
    child.on('error',finish);child.on('exit',()=>finish(new Error('Codex model list unavailable')));child.stdin.on('error',finish);
    createInterface({input:child.stdout}).on('line',line=>{let m;try{m=JSON.parse(line);}catch{return;}
      if(m.error)return finish(new Error(m.error.message||'Codex model list failed'));
      if(m.id===1){send({method:'initialized',params:{}});send({id:2,method:'model/list',params:{limit:100}});}
      if(m.id===2){models.push(...(m.result?.data||[]));if(m.result?.nextCursor&&models.length<500)send({id:2,method:'model/list',params:{limit:100,cursor:m.result.nextCursor}});else finish();}
    });
    send({id:1,method:'initialize',params:{clientInfo:{name:'easel-settings',version:'1'},capabilities:{}}});
  });
}
function claudeChoices(p) {
  // A row names itself by `id` (model-catalog) or `model` (a raw Codex row).
  const rows=p.catalog.map(m=>({id:m.id||m.model||'',label:m.displayName||m.id||m.model||'',detail:m.id||m.model||''})).filter(r=>r.id);
  const alias=String(p.model||'');
  if(alias&&!rows.some(r=>r.id===alias)){
    const family=rows.find(r=>r.id.includes(alias));
    if(family)return rows.map(r=>r===family?{...r,id:alias,detail:`${alias} → ${r.id}`}:r);
  }
  return rows;
}
// The open models (and, hosted, Claude), marked for capability (●, out of five) and price ($).
const openChoices=(info=OPEN_MODEL_INFO)=>Object.values(info).map(m=>({id:m.id,label:m.label,detail:`${'●'.repeat(m.smart)}${'○'.repeat(5-m.smart)}  ${'$'.repeat(m.cost)}`}));
export function pickerModels(p) {
  // Hosted offers the same open models plus Claude, paid in braincells, and Automatic —
  // the relay's own default. Nothing custom: the relay decides what it runs.
  // A curated account sees only its curator's menu, without Automatic.
  const menu=curation();
  if(p.backend==='ac'&&menu)return openChoices(HOSTED_MODEL_INFO).filter(c=>menu.models.includes(c.id)).map(c=>c.id===menu.default?{...c,detail:`${c.detail}  curated${menu.by?` by ${menu.by}`:''}`}:c);
  if(p.backend==='ac')return [{id:'',label:'Automatic',detail:'aesthetic.computer default'},...openChoices(HOSTED_MODEL_INFO)];
  const choices=p.backend==='open'?openChoices()
    :p.backend==='openai'?Object.values(OPENAI_MODEL_INFO).map(m=>({id:m.id,label:m.label,detail:m.note}))
    // The CLI resolves a family alias to a dated id; a resolved id selects its family row instead of growing a "custom" row.
    // Claude: the catalog the Models API answered with, when one has been
    // fetched (model-catalog.mjs); a family alias the CLI resolves ('opus')
    // selects the newest row of that family. Without a catalog, the families.
    // A model on this computer: exactly what the server has, nothing to default to.
    :['ollama','lmstudio','llamacpp'].includes(p.backend)?(p.catalog||[]).map(x=>({id:x.model,label:x.displayName||x.model}))
    :p.backend==='claude'?(p.catalog?.length?claudeChoices(p):[['fable','Claude Fable 5.1'],['opus','Claude Opus 5'],['sonnet','Claude Sonnet 5'],['haiku','Claude Haiku 4.5']].map(([family,label])=>{const resolved=String(p.model||'').includes(family)?p.model:family;return {id:resolved,label,detail:resolved};}))
    :[{id:'',label:'CLI default'},...(p.catalog||[]).filter(x=>!x.hidden).map(x=>({id:x.model,label:x.displayName||x.model}))];
  if(!choices.some(x=>x.id===p.model)&&(p.model||!BACKENDS[p.backend]?.local))choices.unshift({id:p.model,label:p.model||'CLI default',detail:p.model?'custom':''});
  return choices;
}
// A settings change, checked: the provider, a model it can run, and an effort
// it accepts. Hosted runs any open model and manages effort itself.
export function normalizeSettings(patch,previous) {
  const provider=patch.provider||previous.provider,selected=BACKENDS[provider],changed=provider!==previous.provider;
  if(!selected)throw Error(`Unknown provider ${provider}`);
  const next={provider,model:patch.model??(changed?selected.defaultModel:previous.model),effort:patch.effort??(changed?'':previous.effort),autopublish:patch.autopublish??previous.autopublish};
  if(provider==='ac'){
    if(patch.effort!==undefined&&patch.effort!=='')throw Error('AC hosted manages effort itself');
    if(patch.model&&!hostedModel(patch.model))throw Error(`AC hosted runs ${Object.values(HOSTED_MODEL_INFO).map(m=>m.label).join(', ')}, or Automatic`);
    next.model=hostedModel(next.model);next.effort='';
    const menu=curation();
    if(menu&&!next.model)next.model=menu.default;
    if(menu&&!menu.models.includes(next.model))throw Error(`Your AC models are curated${menu.by?` by ${menu.by}`:''}: ${menu.models.map(id=>Object.values(HOSTED_MODEL_INFO).find(m=>m.id===id)?.label||id).join(', ')}`);
  }
  if(provider==='claude'&&!['','low','medium','high','xhigh','max'].includes(next.effort))throw Error('Unsupported Claude reasoning effort');
  return next;
}
export function pickerEfforts(p) {
  if(p.backend==='ac'||p.backend==='open'||p.backend==='openai')return [''];
  if(p.backend==='claude')return ['', 'low','medium','high','xhigh','max'];
  const selected=p.catalog?.find(x=>p.model?x.model===p.model:x.isDefault);
  return ['',...(selected?.supportedReasoningEfforts||[]).map(x=>x.reasoningEffort)];
}
export function pickerKey(p,key) {
  if(key==='\x1b'||key==='\x03')return {action:'cancel'};
  if(key==='\r'||key==='\n')return p.row===3?{action:'apply'}:{...p,row:p.row+1};
  if(['\t','\x1b[B','\x1b[A','\x1b[Z'].includes(key))return {...p,row:(p.row+(['\x1b[A','\x1b[Z'].includes(key)?3:1))%4};
  if(!['\x1b[C','\x1b[D',' '].includes(key)||p.row===3)return p;
  const direction=key==='\x1b[D'?-1:1;
  const cycle=(values,value)=>values[(Math.max(0,values.indexOf(value))+direction+values.length)%values.length];
  if(p.row===0){const backend=cycle(['ac','claude','codex','open','openai'],p.backend);return {...p,backend,model:BACKENDS[backend].defaultModel,effort:''};}
  if(p.row===1)return {...p,model:cycle(pickerModels(p).map(x=>x.id),p.model),effort:''};
  return {...p,effort:cycle(pickerEfforts(p),p.effort)};
}
export function pickerLines(p) {
  return ['Model settings','',...[
    `Provider   ${p.backend==='ac'?'AC hosted':p.backend+' · your CLI account'}`,
    `Model      ${pickerModels(p).find(x=>x.id===p.model)?.label||p.model}`,
    `Effort     ${p.backend==='ac'?'provider managed':p.effort||'default'}`,
    'Apply',
  ].map((line,i)=>(p.row===i?'› ':'  ')+line),'',p.loading?'Loading Codex models…':p.error||'↑ ↓ / Tab field · ← → choice · Enter next/apply · Esc cancel',
  p.backend==='ac'?'Open models paid in braincells · Settings apply to the next turn':'Custom model: /model NAME · Settings apply to the next turn'];
}

export function drawerOptions(p) {
  if(p.row===0)return [
    {id:'ac',label:'AC hosted'},
    {id:'claude',label:'Bring your own provider · Claude'},
    {id:'codex',label:'Bring your own provider · Codex'},
  ];
  if(p.row===1)return pickerModels(p);
  if(p.row===2)return pickerEfforts(p).map(id=>({id,label:id|| (p.backend==='ac'?'Provider managed':'Model default')}));
  return [{id:'apply',label:'Apply settings'}];
}
export function drawerIndex(p) {
  const value=[p.backend,p.model,p.effort,'apply'][p.row];
  return Math.max(0,drawerOptions(p).findIndex(x=>x.id===value));
}
export function drawerSelect(p,index) {
  const choice=drawerOptions(p)[index];if(!choice)return p;
  if(p.row===3)return {action:'apply'};
  const next=p.row===0?{...p,backend:choice.id,model:BACKENDS[choice.id].defaultModel,effort:'',row:1}
    :p.row===1?{...p,model:choice.id,effort:'',row:2}:{...p,effort:choice.id,row:3};
  return {...next,index:drawerIndex(next)};
}
export function drawerKey(p,key) {
  if(key==='\x1b'||key==='\x03')return {action:'cancel'};
  if(key==='\r'||key==='\n')return drawerSelect(p,p.index??drawerIndex(p));
  if(['\t','\x1b[Z','\x1b[C','\x1b[D'].includes(key)){
    const row=(p.row+(['\x1b[Z','\x1b[D'].includes(key)?3:1))%4;
    const next={...p,row};return {...next,index:drawerIndex(next)};
  }
  if(key==='\x1b[A'||key==='\x1b[B'){
    const count=drawerOptions(p).length;
    return {...p,index:((p.index??drawerIndex(p))+(key==='\x1b[A'?-1:1)+count)%count};
  }
  return p;
}
