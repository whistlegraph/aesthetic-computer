// Offline TUI integration with private temporary account/history stores.
import os from 'node:os';
import {syncBuiltinESMExports} from 'node:module';
import {mkdirSync,writeFileSync,appendFileSync} from 'node:fs';
import {join,dirname} from 'node:path';
import {createHash} from 'node:crypto';
import {EventEmitter} from 'node:events';
const root=dirname(process.env.AESEL_TEST_LOG);os.homedir=()=>root;process.env.HOME=root;syncBuiltinESMExports(); // paths.mjs reads HOME before homedir()
const {ACSession}=await import('../src/ac-session.mjs');
const {BACKENDS}=await import('../src/backends.mjs');
const {Audience}=await import('../src/audience.mjs');
const {Diagnostics}=await import('../src/diagnostics.mjs');
const {DISCLOSURE_VERSION}=await import('../src/required-sharing.mjs');
const owner='fixture-harness',dir=join(root,'.config/aesel/disclosures');mkdirSync(dir,{recursive:true});
writeFileSync(join(dir,createHash('sha256').update(owner).digest('hex')+'.json'),JSON.stringify({owner,version:DISCLOSURE_VERSION,acceptedAt:new Date().toISOString()}));
ACSession.prototype.read=()=>({access_token:'fixture',user:{sub:owner,handle:'tester'}});ACSession.prototype.token=async()=>'fixture';ACSession.prototype.watch=function(){return this;};ACSession.prototype.unwatch=()=>{};
Audience.prototype.watch=()=>{};Diagnostics.prototype.watch=async()=>{};
globalThis.fetch=async url=>{if(String(url).endsWith('/api/aesel-transcripts'))return {ok:true,json:async()=>({})};throw Error('Network disabled in harness fixture');};
const log=value=>appendFileSync(process.env.AESEL_TEST_LOG,JSON.stringify(value)+'\n');
globalThis.WebSocket = class {
 readyState=1;
 constructor(url) {
  if (String(url).endsWith('/rax/agent')) queueMicrotask(()=>this.say({type:'lane:welcome'}));
 }
 say(value){this.onmessage?.({data:JSON.stringify(value)});}
 send(raw){
  const m=JSON.parse(raw);
  if(m.type==='lane:hello') this.say({type:'lane:flying'});
  if(m.type==='lane:do'&&m.verb==='perf'&&m.args[0]?.sampleMs){
   log({event:'sample',target:m.args[0]});
   this.say({type:'lane:done',id:m.id,result:{ok:true,mode:'cadence',scene:'rax',focused:true,renderer:'webgpu',
    width:1280,height:720,dpr:1,resting:false,ms:2000,frames:240,draws:60,displayFps:120,drawFps:30,p95Ms:9,stalls:0,stallMs:50,revision:'abc1234',bootRevision:'abc1234'}});
  }
 }
 close(){this.readyState=3;this.onclose?.({});}
};
class Engine extends EventEmitter{
 constructor(options){super();Object.assign(this,options);this.threadId='fixture';this.turns=0;}
 async connect(){if(this.model==='broken')throw Error('Fixture provider unavailable');log({event:'connected',context:this.developerInstructions,socket:this.environment.AESEL_HARNESS_SOCKET});return {model:this.model||'fixture-model'};}
 close(){}
 async startTurn(text){
  this.turns++;this.emit('notification',{method:'turn/started',params:{turn:{id:'fixture-turn'}}});
  try{
   if(text.startsWith('switch provider')){log({event:'tool',result:await this.settings({action:'update',provider:'codex',model:'fixture-model'})});}
   else if(text.startsWith('fail switch')){log({event:'tool',result:await this.settings({action:'update',provider:'claude',model:'broken'})});}
   else if(text.startsWith('open settings')){log({event:'tool',result:await this.settings({action:'open'})});}
   else log({event:'read',result:await this.settings({action:'read'})});
  }catch(error){log({event:'error',message:error.message});}
  this.emit('notification',{method:'item/agentMessage/delta',params:{itemId:'reply-'+this.turns,delta:'Settings request handled.'}});
  this.emit('notification',{method:'turn/completed',params:{turn:{status:'completed'}}});
 }
 interrupt(){}
}
for(const backend of Object.values(BACKENDS))backend.Engine=Engine;
