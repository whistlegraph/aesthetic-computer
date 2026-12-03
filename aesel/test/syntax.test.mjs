import './own-ink.mjs';
import test from 'node:test';
import assert from 'node:assert/strict';
import {syntaxSpans,syntaxLine} from '../src/syntax.mjs';
import {renderFrame,cleanText} from '../src/render.mjs';
test('token colors distinguish comments, keywords, numbers and strings without changing text',()=>{
 const source='/* hello\nworld */ const value = "pink" + 42;',spans=syntaxSpans(source);
 assert.deepEqual(new Set(spans.map(s=>s.tone)),new Set(['muted','prompt','soft','status','highlight','punct']));
 assert.equal(syntaxLine(source,spans,0,source.length,(_,text)=>text),source);
 assert.doesNotThrow(()=>syntaxSpans('const x = "unfinished'));
});
test('fenced source is highlighted and retains clean terminal text',()=>{
 const state={entries:[{kind:'assistant',text:'```js\nconst x = 42;\n```'}],input:'',status:'ready'};
 const plain=renderFrame(state,80,24,false),colored=renderFrame(state,80,24,true);
 assert.match(plain,/const x = 42/);assert.equal(cleanText(colored),cleanText(plain));
 assert.match(colored,/const\x1b/);
});

test('raw command source is absent while wrapped URLs retain complete hyperlink targets',()=>{
 const url='https://aesthetic.computer/@jeffrey/a-long-piece-name-for-testing';
 const state={entries:[{kind:'command',text:"node <<'JS'\nconst color = 42;\nJS"},{kind:'assistant',text:'Live at '+url}],input:'',status:'ready'};
 const output=renderFrame(state,48,30,true);
 assert.doesNotMatch(cleanText(output),/node <<|const color/);
 assert.ok(output.includes('\x1b]8;;'+url+'\x07'));
 assert.equal(cleanText(output),cleanText(renderFrame(state,48,30,false)));
});
test('names are read by their neighbours: calls, properties and values',()=>{
 const source='const n = fn(a.b, null);',spans=syntaxSpans(source);
 const tone=word=>spans.find(s=>source.slice(s.start,s.end)===word)?.tone;
 assert.equal(tone('fn'),'call');assert.equal(tone('b'),'prop');assert.equal(tone('a'),'soft');
 assert.equal(tone('null'),'highlight');assert.equal(tone('const'),'prompt');
});
test('code stands on its own ground and an unfinished block blinks a caret on the clock',()=>{
 const base={profile:{name:'pro'},entries:[{kind:'user',text:'go'},{kind:'assistant',text:'```js\nconst x = fn(1);'}],input:'',status:'working',busy:true};
 const on=renderFrame({...base,mascotMs:0},80,24,true),off=renderFrame({...base,mascotMs:500},80,24,true);
 assert.match(on,/48;(2;24;19;38|5;\d+)m/);const row=f=>cleanText(f).split('\n').find(l=>l.includes('const x')).trimEnd();
 assert.ok(row(on).endsWith('fn(1);▌'));assert.ok(row(off).endsWith('fn(1);'));
 const done=renderFrame({...base,entries:[base.entries[0],{kind:'assistant',text:'```js\nconst x = fn(1);\n```'}],mascotMs:0},80,24,true);
 assert.ok(row(done).endsWith('fn(1);'));
});
