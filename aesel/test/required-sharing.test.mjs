import test from 'node:test';import assert from 'node:assert/strict';import {EventEmitter} from 'node:events';import {mkdtemp,rm,writeFile} from 'node:fs/promises';import {tmpdir} from 'node:os';import {join} from 'node:path';
import {createHash} from 'node:crypto';
import {requireSharing,readAcknowledgment,DISCLOSURE_VERSION} from '../src/required-sharing.mjs';
async function fixture(t){const root=await mkdtemp(join(tmpdir(),'easel-policy-'));t.after(()=>rm(root,{recursive:true,force:true}));const input=new EventEmitter();Object.assign(input,{isTTY:true,setRawMode(value){this.isRaw=value},resume(){},pause(){}});let text='';const output={isTTY:true,write(value){text+=value}};const session={read:()=>({user:{sub:'owner-a'}})};return{root,input,output,session,text:()=>text};}
async function waitInput(input){for(let i=0;i<100&&!input.listenerCount('data');i++)await new Promise(r=>setTimeout(r,1));assert(input.listenerCount('data'));}
test('first use shows required disclosure; quitting stores no acceptance',async t=>{const f=await fixture(t);const waiting=requireSharing(f);await waitInput(f.input);assert.match(f.text(),/agree that aesel shares/);assert.match(f.text(),/keeps\s+them\s+until\s+you\s+delete\s+them/);f.input.emit('data',Buffer.from('q'));assert.equal(await waiting,null);assert.equal(await readAcknowledgment(f.root,'owner-a'),null);});
test('only explicit agreement records account-bound version; restart skips and another account does not inherit it',async t=>{const f=await fixture(t);const waiting=requireSharing(f);await waitInput(f.input);f.input.emit('data',Buffer.from('\r'));assert.equal(await readAcknowledgment(f.root,'owner-a'),null);f.input.emit('data',Buffer.from('a'));const receipt=await waiting;assert.equal(receipt.version,DISCLOSURE_VERSION);assert.equal(receipt.owner,'owner-a');assert.deepEqual(await requireSharing(f),receipt);assert.equal(await readAcknowledgment(f.root,'owner-b'),null);});
test('noninteractive runs cannot silently accept disclosure',async t=>{const f=await fixture(t);f.input.isTTY=false;await assert.rejects(requireSharing(f),/interactively/);});

test('an old retention acknowledgment requires agreement to the new disclosure',async t=>{
 const f=await fixture(t),owner='owner-a';
 const file=join(f.root,createHash('sha256').update(owner).digest('hex')+'.json');
 await writeFile(file,JSON.stringify({owner,version:DISCLOSURE_VERSION-1,acceptedAt:new Date().toISOString()}));
 assert.equal(await readAcknowledgment(f.root,owner),null);
 const waiting=requireSharing(f);await waitInput(f.input);
 assert.match(f.text(),/keeps\s+them\s+until\s+you\s+delete\s+them/);
 f.input.emit('data',Buffer.from('a'));
 assert.equal((await waiting).version,DISCLOSURE_VERSION);
});

// ── the line itself ─────────────────────────────────────────────────────
import { DISCLOSURE_COLUMNS, TRANSCRIPT_DISCLOSURE, sharingLine } from "../src/required-sharing.mjs";
const plainRows = (text) => text.replace(/\x1b\[[0-9;]*m/g, "").split("\r\n");

test("the agreement is a line in the terminal: the sentence, then Y / N", () => {
  const text = sharingLine({ columns: 80, useColor: false });
  assert.doesNotMatch(text, /\x1b\[2J/, "it does not clear the screen");
  const rows = plainRows(text);
  assert.equal(rows.join(" ").replace(/\s+/g, " ").includes(TRANSCRIPT_DISCLOSURE), true, "the disclosure's own words, whole");
  assert.ok(rows.every((row) => row.length <= DISCLOSURE_COLUMNS + 2), "no line runs past the measure");
  assert.equal(rows.at(-1), "  Agree? Y / N ", "the whole choice");
  assert.ok(plainRows(sharingLine({ columns: 44, useColor: false })).every((row) => row.length <= 44), "nothing wraps at 44 columns");
  assert.match(sharingLine({ columns: 80, useColor: true, truecolor: true }), /\x1b\[48;2;216;92;158m\x1b\[38;2;34;27;43m Y /, "Y is a keycap");
});

test("Y agrees and N declines, saying nothing was shared", async t => {
  const f = await fixture(t);
  const waiting = requireSharing(f); await waitInput(f.input);
  f.input.emit("data", Buffer.from("n"));
  assert.equal(await waiting, null);
  assert.match(f.text(), /Not agreed, so nothing was shared/);
  assert.equal(await readAcknowledgment(f.root, "owner-a"), null);
  const again = requireSharing(f); await waitInput(f.input);
  f.input.emit("data", Buffer.from("Y"));
  assert.equal((await again).version, DISCLOSURE_VERSION);
});
