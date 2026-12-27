// Use the terminal Aesel's Codex transport. One private ask gets one
// short-lived thread, without the TUI's workspace or interactive tools.
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { AppServer } from '../../aesel/src/app-server.mjs';

const device = 'https://auth.openai.com/codex/device';
const userCode = /^[A-Z0-9]{4,6}-[A-Z0-9]{4,6}$/;

// Reuse Aesel's CLI handshake without opening a model thread. The CLI
// owns sign-in and refresh. Only an explicit request may issue a code.
class AccountBridge extends AppServer {
  newThread() { return this.request('account/read',{refreshToken:false}); }
}

export async function codexAccount({show,model,signal = AbortSignal.timeout(15000),command,args} = {}) {
  signal.throwIfAborted();
  const engine = new AccountBridge({cwd:tmpdir(),command,args,dynamicTools:[]});
  const done = Promise.withResolvers();
  let login;
  const stop = () => { done.resolve(false); engine.close(); };
  engine.on('fatal',stop);
  engine.on('request',stop);
  engine.on('protocolError',stop);
  engine.on('notification',({method,params}) => {
    if (login && method === 'account/login/completed' && params.loginId === login)
      done.resolve(params.success === true);
  });
  signal.addEventListener('abort',stop,{once:true});
  // Account authentication alone can succeed on a profile that cannot
  // run the worker's pinned model. Never substitute the account default.
  async function available(account) {
    if (account?.type !== 'chatgpt') return false;
    if (model === undefined) return true;
    if (typeof model !== 'string' || !model) return false;
    let cursor;
    for (let page=0; page<5; page++) {
      signal.throwIfAborted();
      const {data,nextCursor} = await engine.request('model/list',{limit:100,includeHidden:false,cursor});
      if (!Array.isArray(data)) return false;
      if (data.some(m=>m?.model===model && !m.hidden)) return true;
      if (!nextCursor || nextCursor===cursor) return false;
      cursor = nextCursor;
    }
    return false;
  }
  try {
    const {account} = await engine.connect();
    if (account) return await available(account);
    if (!show) return false;
    const reply = await engine.request('account/login/start',{type:'chatgptDeviceCode'});
    if (reply.type !== 'chatgptDeviceCode' || reply.verificationUrl !== device || !reply.loginId ||
        typeof reply.userCode !== 'string' || !userCode.test(reply.userCode)) return false;
    login = reply.loginId;
    show(reply.userCode);
    if (!await done.promise) return false;
    return await available((await engine.request('account/read',{refreshToken:false})).account);
  } finally {
    signal.removeEventListener('abort',stop);
    engine.close();
  }
}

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

export async function codexTurn({model,instructions,content,signal,schema,tools = [],call,sourceRemaining,limit = 512}, {command,args} = {}) {
  signal.throwIfAborted();
  const cwd = await mkdtemp(join(tmpdir(),'rax-ask-'));
  const engine = new AskBridge({cwd,command,args,model,effort:'medium',dynamicTools:tools,
    developerInstructions:schema ? instructions : instructions+' Use {"key":null,"to":null} for unsupported requests. Use no tools.'});
  engine.schema = schema ?? {
    type:'object',additionalProperties:false,required:['key','to'],
    properties:{
      key:{type:['string','null'],enum:[...content.options.map(o=>o.key),null]},
      to:{type:['number','string','null']},
    },
  };
  const done = Promise.withResolvers();
  const stop = () => { done.resolve(null); engine.close(); };
  let answer, detail = 'no answer', refused = 0, lostAccess = false;
  engine.on('fatal',stop);
  engine.on('protocolError',stop);
  engine.on('request',({method,id,params:p}) => {
    if (!call || method !== 'item/tool/call' || !engine.threadId || p?.threadId !== engine.threadId ||
        !tools.some(t=>t.name === p.tool)) return stop();
    try {
      const text = call(p.tool,p.arguments);
      const contentItems = [{type:'inputText',text}];
      const left = sourceRemaining?.();
      if (left <= 12) contentItems.push({type:'inputText',text:left
        ? `${left} source lookups left. Finish the patch or review soon.`
        : 'Last source lookup. Submit your final answer now. Decline if the evidence is insufficient.'});
      engine.respond(id,{success:true,contentItems});
    } catch (error) {
      // A typo in a bounded source lookup shouldn't discard an entire turn.
      // The failed call still consumes its allowance. Never echo arguments.
      if (error?.code === 'RAX_BAD_QUERY' && /^(?:rax|ac)_(?:read|search)$/.test(p.tool)) {
        const text = 'Invalid source query. Use a listed file and 1-based inclusive lines, or search for 1 to 120 literal characters.';
        return engine.respond(id,{success:false,contentItems:[{type:'inputText',text}]});
      }
      // Let a final batch of parallel calls drain without losing a finished
      // patch. No extra source is read. Repeated attempts still stop the turn.
      if (error?.code === 'RAX_SOURCE_LIMIT' && /^(?:rax|ac)_(?:read|search)$/.test(p.tool)) {
        detail = 'source limit';
        if (++refused <= 8) {
          const text = 'Source limit reached. Do not call tools again. Submit your final answer now or decline if uncertain.';
          return engine.respond(id,{success:false,contentItems:[{type:'inputText',text}]});
        }
      }
      stop();
    }
  });
  engine.on('notification',({method,params:p}) => {
    if (method === 'model/rerouted') return stop();
    if (!p || !engine.threadId || p.threadId !== engine.threadId) return;
    if (method === 'item/completed' && p.item?.type === 'agentMessage' && p.item.phase !== 'commentary')
      answer = p.item.text;
    if (method === 'turn/completed') {
      // Only a terminal provider error can pause a host. Model output,
      // tool responses and transient stream notifications cannot do so.
      const error = p.turn?.error;
      lostAccess = p.turn?.status === 'failed' && (error?.codexErrorInfo === 'unauthorized' ||
        /model[^\n]{0,120}not supported[^\n]{0,80}account/i.test(error?.message ?? ''));
      done.resolve(p.turn?.status === 'completed' ? answer : null);
    }
  });
  signal.addEventListener('abort',stop,{once:true});
  try {
    signal.throwIfAborted();
    const session = await engine.connect();
    if (session.model !== model || session.modelProvider !== 'openai' || !session.thread.ephemeral ||
        session.sandbox?.type !== 'readOnly' || session.sandbox.networkAccess || session.approvalPolicy !== 'never')
      throw Error('Unexpected Codex thread settings');
    const {account} = await engine.request('account/read',{refreshToken:false});
    if (account?.type !== 'chatgpt') throw Object.assign(Error('Codex needs a ChatGPT login'),{reason:'login'});
    await engine.startTurn(JSON.stringify(content));
    const text = await done.promise;
    if (lostAccess) throw Object.assign(Error('Check Codex model access'),{reason:'login'});
    if (typeof text !== 'string' || !text || text.length > limit)
      throw Object.assign(Error('No Codex decision'),{detail:signal.aborted ? 'timeout' : detail});
    return {text};
  } finally {
    signal.removeEventListener('abort',stop);
    engine.close();
    await rm(cwd,{force:true,recursive:true});
  }
}
