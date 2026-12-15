import { test } from 'node:test';
import assert from 'node:assert/strict';
import { codexTurn } from '../bin/ask-codex.mjs';
import { aeselProposer } from '../bin/ask-candidate.mjs';

// Speak the CLI's stdio protocol through Aesel's real bridge, without an
// account, a network call or a turn on someone's subscription.
function fixture() {
  const {createInterface} = require('node:readline');
  const assert = require('node:assert/strict');
  const mode = process.argv[1];
  const send = obj => process.stdout.write(JSON.stringify(obj)+'\n');
  const notify = (method,params) => send({method,params:{threadId:'ask',...params}});
  const value = {key:'radius',to:6};
  createInterface({input:process.stdin}).on('line',line => {
    const {id,method,params:p} = JSON.parse(line);
    const reply = result => send({id,result});
    switch (method) {
      case 'initialize':
        assert.equal(p.clientInfo.name,'aesel');
        return reply({});
      case 'initialized': return;
      case 'account/rateLimits/read': return reply({});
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
        assert.deepEqual(p.dynamicTools,[]);
        return reply({model:mode === 'fallback' ? 'different' : p.model,modelProvider:p.modelProvider,
          thread:{id:'ask',ephemeral:p.ephemeral},approvalPolicy:p.approvalPolicy,
          sandbox:{type:'readOnly',networkAccess:mode === 'network'}});
      case 'account/read':
        return reply({account:mode === 'off' ? null : {type:mode === 'api' ? 'apiKey' : 'chatgpt'}});
      case 'turn/start':
        assert.equal(p.threadId,'ask');
        assert.deepEqual(JSON.parse(p.input[0].text),{task:'please extend the radio',options:[{key:'radius'}]});
        assert.equal(p.outputSchema.additionalProperties,false);
        assert.deepEqual(p.outputSchema.properties.key.enum,['radius',null]);
        reply({turn:{id:'one'}});
        if (mode === 'hang') return;
        if (mode === 'request') return send({id:9,method:'item/commandExecution/requestApproval',params:{}});
        if (mode === 'reroute') return notify('model/rerouted',{toModel:'other'});
        const answer = mode === 'unsupported' ? {key:null,to:null} : value;
        notify('item/completed',{item:{type:'agentMessage',phase:'commentary',text:'working'}});
        notify('item/completed',{item:{type:'agentMessage',phase:'final_answer',text:JSON.stringify(answer)}});
        notify('item/completed',{threadId:'other',item:{type:'agentMessage',text:'ignore'}});
        return notify('turn/completed',{turn:{status:mode === 'failure' ? 'failed' : 'completed'}});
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

test('provider mistakes, failed turns, mismatched models and tool requests cannot authorize a change',async () => {
  assert.throws(() => aeselProposer({backend:'other'}),/Unknown ask backend/);
  for (const mode of ['off','api','fallback','network','request','reroute','failure'])
    await assert.rejects(run(mode),{reason:'model'},mode);
});

test('cancelling a stalled Codex reply closes the bridge',async () => {
  await assert.rejects(run('hang',AbortSignal.timeout(300)),{reason:'model'});
});
