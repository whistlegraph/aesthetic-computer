import { test } from "node:test";
import assert from "node:assert/strict";
import { createMemoryHandler } from "../netlify/functions/account-memory.mjs";

test("owner and scope come solely from the credential and the allowed feature", async () => {
  const docs = new Map(), writes = [];
  const key = filter => JSON.stringify(filter._id);
  const collection = {
    findOneAndUpdate: async (filter, pipeline) => {
      writes.push(filter);
      const entry = pipeline[0].$set.notes.$cond[2].$slice[0].$concatArrays[1].$literal[0];
      const doc = { notes: [entry] };
      docs.set(key(filter), doc);
      return doc;
    },
    findOne: async filter => docs.get(key(filter)),
    deleteOne: async filter => docs.delete(key(filter)),
  };
  const call = createMemoryHandler({
    authorize: async headers => headers.authorization && { sub: headers.authorization },
    connect: async () => ({ db: { collection: () => collection }, disconnect: async () => {} }),
  });
  const request = (method, owner, scope, note, extra) => call({ httpMethod: method,
    headers: { authorization: owner }, queryStringParameters: { scope, ...extra }, body: JSON.stringify(note) });
  const note = { key: "clock-1", text: "Clock one." };
  assert.equal((await request("POST", "", "rax-radio", note)).statusCode, 401);
  assert.equal((await request("POST", "a", "rax-radio", { ...note, owner: "b" })).statusCode, 400);
  assert.equal((await request("POST", "a", "rax-radio", note)).statusCode, 200);
  assert.deepEqual(writes, [{ _id: { owner: "a", scope: "rax-radio" } }]);
  for (const [owner, scope] of [["b", "rax-radio"], ["a", "bots"]]) {
    const result = await request("GET", owner, scope);
    assert.deepEqual(JSON.parse(result.body).notes, []);
  }
  assert.equal((await request("GET", "b", "rax-radio", undefined, { owner: "a" })).statusCode, 400);
  await request("DELETE", "b", "rax-radio");
  assert.equal(JSON.parse((await request("GET", "a", "rax-radio")).body).notes[0].text, note.text);
  await request("DELETE", "a", "rax-radio");
  assert.deepEqual(JSON.parse((await request("GET", "a", "rax-radio")).body).notes, []);
});
