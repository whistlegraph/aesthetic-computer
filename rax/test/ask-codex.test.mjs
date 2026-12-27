import { test } from 'node:test';
import assert from 'node:assert/strict';
import { codexAccount, codexTurn } from '../bin/ask-codex.mjs';
import { aeselProposer } from '../bin/ask-candidate.mjs';

// Speak the CLI's stdio protocol through Aesel's real bridge, without an
// account, a network call or a turn on someone's subscription.
function fixture() {
  const {createInterface} = require('node:readline');
  const assert = require('node:assert/strict');
  const mode = process.argv[1], query = ['query','last','loop'].includes(mode);
  const send = obj => process.stdout.write(JSON.stringify(obj)+'\n');
  const notify = (method,params) => send({method,params:{threadId:'ask',...params}});
  const value = {key:'radius',to:6};
  let connected = !['off','login','bad-url'].includes(mode);
  createInterface({input:process.stdin}).on('line',line => {
    const {id,method,params:p,result} = JSON.parse(line);
    const reply = result => send({id,result});
    switch (method) {
      case 'initialize':
        assert.equal(p.clientInfo.name,'aesel');
        return reply({});
      case 'initialized': return;
      case 'account/rateLimits/read': return reply({});
      case 'model/list':
        assert.equal(p.includeHidden,false);
        if (mode === 'missing') return reply({data:[{model:'other',isDefault:true}]});
        if (mode === 'hidden') return reply({data:[{model:'gpt-6.3-astra',hidden:true}]});
        if (mode === 'cycle' || !p.cursor) return reply({data:[],nextCursor:'second'});
        assert.equal(p.cursor,'second');
        return reply({data:[{model:'gpt-6.3-astra'}],nextCursor:null});
      case 'thread/start':
        assert.equal(require('node:fs').realpathSync(p.cwd),process.cwd());
        assert.equal(p.model,'gpt-6.3-astra');
        assert.equal(p.ephemeral,true);
        assert.equal(p.approvalPolicy,'never');
        assert.equal(p.allowProviderModelFallback,false);
        assert.equal(p.sandbox,'read-only');
        assert.equal(p.config['features.shell_tool'],false);
        assert.equal(p.config['features.apps'],false);
        assert.equal(p.config.web_search,'disabled');
        assert.deepEqual(p.dynamicTools.map(t=>t.name),query ? ['rax_read'] : []);
        return reply({model:mode === 'fallback' ? 'different' : p.model,modelProvider:p.modelProvider,
          thread:{id:'ask',ephemeral:p.ephemeral},approvalPolicy:p.approvalPolicy,
          sandbox:{type:'readOnly',networkAccess:mode === 'network'}});
      case 'account/read':
        return reply({account:connected ? {type:mode === 'api' ? 'apiKey' : 'chatgpt'} : null});
      case 'account/login/start':
        assert.equal(p.type,'chatgptDeviceCode');
        reply({type:p.type,loginId:'one',userCode:'TEST-12345',
          verificationUrl:mode === 'bad-url' ? 'https://example.com' : 'https://auth.openai.com/codex/device'});
        connected = true;
        setTimeout(() => notify('account/login/completed',{loginId:'one',success:true}),20);
        return;
      case 'turn/start':
        assert.equal(p.threadId,'ask');
        assert.deepEqual(JSON.parse(p.input[0].text),{task:'please extend the radio',options:[{key:'radius'}]});
        assert.equal(p.outputSchema.additionalProperties,false);
        assert.deepEqual(p.outputSchema.properties.key.enum,['radius',null]);
        reply({turn:{id:'one'}});
        if (query) return send({id:9,method:'item/tool/call',params:{threadId:'ask',tool:'rax_read',arguments:{}}});
        if (mode === 'hang') return;
        if (mode === 'request') return send({id:9,method:'item/commandExecution/requestApproval',params:{}});
        if (mode === 'reroute') return notify('model/rerouted',{toModel:'other'});
        if (mode === 'access') return notify('turn/completed',{turn:{status:'failed',error:{
          message:'The model is not supported for this account: private diagnostic.'}}});
        if (mode === 'expired') return notify('turn/completed',{turn:{status:'failed',error:{
          codexErrorInfo:'unauthorized',message:'private diagnostic'}}});
        const answer = mode === 'unsupported' ? {key:null,to:null} : value;
        notify('item/completed',{item:{type:'agentMessage',phase:'commentary',text:'working'}});
        notify('item/completed',{item:{type:'agentMessage',phase:'final_answer',text:JSON.stringify(answer)}});
        notify('item/completed',{threadId:'other',item:{type:'agentMessage',text:'ignore'}});
        return notify('turn/completed',{turn:{status:mode === 'failure' ? 'failed' : 'completed'}});
      case undefined:
        assert.ok(query);
        if (mode === 'loop') return send({id:id+1,method:'item/tool/call',params:{threadId:'ask',tool:'rax_read',arguments:{}}});
        assert.equal(id,9);
        assert.equal(result.success,mode === 'last');
        if (mode === 'last') {
          assert.equal(result.contentItems[0].text,'source');
          assert.match(result.contentItems[1].text,/Last source lookup/);
        } else assert.match(result.contentItems[0].text,/listed file|Source limit reached/);
        assert.doesNotMatch(JSON.stringify(result),/private/);
        notify('item/completed',{item:{type:'agentMessage',text:JSON.stringify(value)}});
        return notify('turn/completed',{turn:{status:'completed'}});
      default: assert.fail(method);
    }
  });
}

function run(mode,signal) {
  const propose = aeselProposer({model:'gpt-6.3-astra',backend:'codex',
    token:() => assert.fail('AC token requested'),
    turn:params => {
      assert.equal('token' in params,false);
      assert.equal('fetchImpl' in params,false);
      return codexTurn({...params,signal:signal || AbortSignal.timeout(5000)}, {
        command:process.execPath,args:['--input-type=commonjs','-e','('+fixture.toString()+')()',mode]});
    }});
  return propose('please extend the radio',[{key:'radius'}]);
}

test('Aesel takes only the final structured answer from a private Codex session',async () => {
  assert.deepEqual(await run('answer'),{key:'radius',to:6});
  assert.deepEqual(await run('unsupported'),{key:null,to:null});
});

test('only explicit sign-in shows a code, and only for the official device flow',async () => {
  const account = (mode,show) => codexAccount({show,command:process.execPath,
    args:['--input-type=commonjs','-e','('+fixture.toString()+')()',mode]});
  const codes = [], show = code => codes.push(code);
  assert.equal(await account('off'),false);
  assert.equal(await account('answer',show),true);
  assert.equal(await account('bad-url',show),false);
  assert.equal(await account('api',show),false);
  assert.deepEqual(codes,[]);
  assert.equal(await account('login',show),true);
  assert.deepEqual(codes,['TEST-12345']);
});

test('provider mistakes, failed turns, mismatched models and tool requests cannot authorize a change',async () => {
  assert.throws(() => aeselProposer({backend:'other'}),/Unknown ask backend/);
  for (const mode of ['off','api','expired','access']) await assert.rejects(run(mode),{reason:'login'},mode);
  for (const mode of ['fallback','network','request','reroute','failure'])
    await assert.rejects(run(mode),{reason:'model'},mode);
});

test('a worker checks the signed-in profile for its exact visible model without starting a thread',async () => {
  const check = mode => codexAccount({model:'gpt-6.3-astra',command:process.execPath,
    args:['--input-type=commonjs','-e','('+fixture.toString()+')()',mode]});
  assert.equal(await check('listed'),true);
  for (const mode of ['missing','off','api','hidden','cycle']) assert.equal(await check(mode),false,mode);
});

test('cancelling a stalled Codex reply closes the bridge',async () => {
  await assert.rejects(run('hang',AbortSignal.timeout(300)),{reason:'model'});
});

test('source exhaustion permits a final answer without allowing unbounded retries',async () => {
  const read = (code,mode='query') => codexTurn({
    model:'gpt-6.3-astra',content:{task:'please extend the radio',options:[{key:'radius'}]},
    signal:AbortSignal.timeout(5000),tools:[{name:'rax_read'}],
    sourceRemaining:()=>0,
    call:()=>{if (!code) return 'source'; throw Object.assign(Error('private'),{code});},
  },{command:process.execPath,args:['--input-type=commonjs','-e','('+fixture.toString()+')()',mode]});
  assert.deepEqual(JSON.parse((await read('RAX_BAD_QUERY')).text),{key:'radius',to:6});
  assert.deepEqual(JSON.parse((await read(null,'last')).text),{key:'radius',to:6});
  assert.deepEqual(JSON.parse((await read('RAX_SOURCE_LIMIT')).text),{key:'radius',to:6});
  await assert.rejects(read('RAX_SOURCE_LIMIT','loop'),{detail:'source limit'});
  await assert.rejects(read('unexpected'),{detail:'no answer'});
});
