// Use the terminal Aesel's Codex transport. One private ask gets one
// short-lived thread, without the TUI's workspace or interactive tools.
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { AppServer } from '../../aesel/src/app-server.mjs';

class AskBridge extends AppServer {
  request(method,params,options) {
    if (method === 'thread/start') params = {
      ...params, ephemeral:true, approvalPolicy:'never', allowProviderModelFallback:false,
      modelProvider:'openai', config:{
        ...params.config, 'features.apps':false, 'features.plugins':false,
        'features.image_generation':false, 'features.multi_agent':false,
        'features.unified_exec':false, 'features.memories':false,
        mcp_servers:{}, project_doc_max_bytes:0,
      },
    };
    if (method === 'turn/start') params = {...params,outputSchema:this.schema};
    return super.request(method,params,options);
  }
}

export async function codexTurn({model,instructions,content,signal}, {command,args} = {}) {
  signal.throwIfAborted();
  const cwd = await mkdtemp(join(tmpdir(),'rax-ask-'));
  const engine = new AskBridge({cwd,command,args,model,effort:'medium',dynamicTools:[],
    developerInstructions:instructions+' Use {"key":null,"to":null} for unsupported requests. Use no tools.'});
  engine.schema = {
    type:'object',additionalProperties:false,required:['key','to'],
    properties:{
      key:{type:['string','null'],enum:[...content.options.map(o=>o.key),null]},
      to:{type:['number','string','null']},
    },
  };
  const done = Promise.withResolvers();
  const stop = () => { done.resolve(null); engine.close(); };
  let answer;
  engine.on('fatal',stop);
  engine.on('protocolError',stop);
  engine.on('request',stop);
  engine.on('notification',({method,params:p}) => {
    if (method === 'model/rerouted') return stop();
    if (!p || !engine.threadId || p.threadId !== engine.threadId) return;
    if (method === 'item/completed' && p.item?.type === 'agentMessage' && p.item.phase !== 'commentary')
      answer = p.item.text;
    if (method === 'turn/completed') done.resolve(p.turn?.status === 'completed' ? answer : null);
  });
  signal.addEventListener('abort',stop,{once:true});
  try {
    signal.throwIfAborted();
    const session = await engine.connect();
    if (session.model !== model || session.modelProvider !== 'openai' || !session.thread.ephemeral ||
        session.sandbox?.type !== 'readOnly' || session.sandbox.networkAccess || session.approvalPolicy !== 'never')
      throw Error('Unexpected Codex thread settings');
    const {account} = await engine.request('account/read',{refreshToken:false});
    if (account?.type !== 'chatgpt') throw Error('Codex needs a ChatGPT login');
    await engine.startTurn(JSON.stringify(content));
    const text = await done.promise;
    if (typeof text !== 'string' || !text || text.length > 512) throw Error('No Codex decision');
    return {text};
  } finally {
    signal.removeEventListener('abort',stop);
    engine.close();
    await rm(cwd,{force:true,recursive:true});
  }
}
