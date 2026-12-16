import test from "node:test";
import assert from "node:assert/strict";
import { raxCoder } from "../src/libaesel.mjs";

test("a fresh review must approve the final edits and tools see only supplied source", async () => {
  const sources = new Map([["world.mjs","first\nsecond\nthird"]]);
  const invoke = async approve => {
    let calls = 0;
    const coder = raxCoder({model:"test",turn:async ({content,call,model}) => {
      assert.equal(model,"test");
      assert.equal(call("rax_read",{file:"world.mjs",start:2,end:2}),"second");
      assert.equal(call("rax_search",{file:"",text:"SEC"}),"world.mjs:2 second");
      assert.throws(()=>call("rax_read",{file:"../other",start:1,end:2}));
      assert.throws(()=>call("exec",{}));
      calls++;
      if (content.patch) return {text:JSON.stringify({approve:approve && calls===4,reason:"fix it"})};
      if (calls===3) assert.equal(content.revision.reason,"fix it");
      return {text:JSON.stringify({edits:[{file:"world.mjs",before:"first",after:String(calls)}]})};
    }});
    return coder({task:"change",sources,writable:[...sources.keys()]});
  };
  assert.deepEqual(await invoke(false),[]);
  assert.equal((await invoke(true))[0].after,"3");
});
