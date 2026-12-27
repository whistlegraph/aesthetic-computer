import test from "node:test";
import assert from "node:assert/strict";
import {mkdtempSync, rmSync, statSync} from "node:fs";
import {tmpdir} from "node:os";
import {join} from "node:path";
import {fleetQueue,leaseMs} from "../src/fleet-queue.mjs";
import {proxEggName} from "../src/names.mjs";

const task = "Fix the top row", owner = "a", slot = "one-0";
const ask = (n, extra={}) => ({owner,project:"ac",task,request:n.toString(16).padStart(32,"0"),...extra});
const ready = {status:"ready",base:"a".repeat(40),checks:2,patch:"diff --git a/example b/example\n"};
function setup(t, options={}) {
  let at = Date.UTC(2026,11,27);
  const now = () => at;
  const open = () => fleetQueue({now,...options});
  const q = open();
  t.after(q.close);
  return {q,tick:ms=>at+=ms,open};
}

test("admission is private, bounded and idempotent under repeated delivery", t => {
  const {q,tick} = setup(t,{daily:3,perAccount:2});
  const first = q.submit(ask(1)).ask;
  assert.equal(q.submit(ask(1)).ask.id,first.id);
  assert.equal(q.submit(ask(1,{task:"another"})).code,409);
  assert.equal(q.submit(ask(2,{task:""})).code,400);
  assert.equal(q.submit(ask(2,{project:"../"})).code,400);
  assert.equal(q.submit(ask(2,{task:"abcd\nsecret"})).code,400);
  assert.equal(q.submit(ask(2)).code,201);
  assert.equal(q.submit(ask(3)).code,429);
  assert.equal(q.submit(ask(1,{owner:"b"})).code,201);
  assert.equal(q.submit(ask(2,{owner:"b"})).code,429);
  for (const action of ["status","cancel","patch"])
    assert.equal(q.inspect({owner:"b",id:first.id,action}).code,404);
  assert.equal(q.submit(ask(4,{owner:"b",follow:first.id})).code,404);
  assert.equal(q.board("a").waiting,2);
  assert.equal(q.board("b").waiting,1);
  assert.doesNotMatch(JSON.stringify(q.board("a")),/Fix the|owner|request|lease/);
  tick(86400001);
  q.sweep();
  assert.equal(q.board("a").waiting,0);
  assert.equal(q.submit(ask(4)).code,201);
  tick(9*86400000);
  q.sweep();
  assert.equal(q.inspect({owner,id:first.id,action:"status"}).code,404);
});

test("separate slots prefer a free handle and enforce parallel and cancellation fences", t => {
  const {q} = setup(t,{parallel:2});
  const a = [1,2,3].map(n=>q.submit(ask(n)).ask);
  const b = q.submit(ask(4,{owner:"b",project:"rax"})).ask;
  const job = q.take({slot}).job;
  assert.equal(job.id,a[0].id);
  assert.equal(q.take({slot}).code,409);
  assert.equal(q.take({slot:"two"}).job.id,b.id);
  assert.equal(q.take({slot:"three"}).job.id,a[1].id);
  assert.equal(q.take({slot:"four"}).code,204);
  assert.equal(q.board(owner).active,2);
  assert.equal(q.report({...job,slot:"two",status:"working"}).code,409);
  assert.equal(q.inspect({owner,id:job.id.slice(0,6),action:"cancel"}).ask.status,"cancelled");
  assert.equal(q.report({...job,slot,status:"testing"}).code,409);
  assert.equal(q.take({slot}).job.id,a[2].id);
  assert.equal(q.board("b").asks[0].project,"rax");
});

test("a dropped connection and a coordinator restart preserve the thread and fence late results", t => {
  const dir = mkdtempSync(join(tmpdir(),"aesel-test-"));
  t.after(()=>rmSync(dir,{recursive:true,force:true}));
  const directory = join(dir,"store");
  const {q,tick,open} = setup(t,{directory});
  const first = q.submit(ask(1)).ask;
  const old = q.take({slot}).job;
  assert.equal(first.prox,proxEggName(first.thread));
  assert.equal(statSync(directory).mode & 0o777,0o700);
  const other = open();
  t.after(other.close);
  assert.equal(other.take({slot:"new"}).code,204);
  tick(leaseMs-100);
  assert.equal(other.report({...old,slot,status:"working"}).code,200);
  tick(leaseMs-100);
  other.sweep();
  assert.equal(other.board(owner).active,1);
  tick(101);
  assert.equal(other.report({...old,slot,status:"working"}).code,409);
  other.sweep();
  const fresh = other.take({slot}).job;
  assert.equal(fresh.thread,old.thread);
  assert.equal(fresh.prox,old.prox);
  assert.notEqual(fresh.lease,old.lease);
  assert.equal(q.report({...old,slot,status:"testing"}).code,409);
  tick(leaseMs);
  other.sweep();
  assert.equal(q.take({slot}).code,204);
  assert.equal(q.board(owner).asks[0].reason,"offline");
});

test("only a current tested lease can store a private artifact, follow-up keeps its prox", t => {
  const {q,tick} = setup(t);
  const first = q.submit(ask(1)).ask;
  const job = q.take({slot}).job;
  assert.equal(q.submit(ask(2,{follow:first.id})).code,409);
  const send = data => q.report({...job,slot,...data}).code;
  assert.equal(send(ready),400);
  assert.equal(send({status:"live"}),400);
  assert.equal(send({status:"failed",reason:"secret stderr"}),400);
  assert.equal(send({status:"reviewing"}),200);
  assert.equal(send({status:"testing"}),200);
  assert.equal(send({status:"working"}),409);
  assert.equal(send({...ready,checks:0}),400);
  assert.equal(send({...ready,patch:ready.patch+"x".repeat(98304)}),400);
  assert.equal(send(ready),200);
  assert.equal(send(ready),409);
  assert.equal(q.inspect({owner,id:job.id,action:"patch"}).patch,ready.patch);
  assert.doesNotMatch(JSON.stringify(q.board(owner)),/diff --git|lease|Fix the/);
  tick(100);
  const follow = q.submit(ask(2,{project:"rax",task:"Also the foot",follow:first.id.slice(0,6)})).ask;
  assert.equal(follow.thread,first.thread);
  assert.equal(follow.project,"ac");
  assert.equal(q.take({slot}).job.reference,task);
  assert.equal(q.demand().active,1);
});

test("a heartbeat cannot extend a stuck turn beyond its hard deadline", t => {
  const {q,tick} = setup(t);
  q.submit(ask(1));
  const job = q.take({slot}).job;
  for (let i=0;i<30;i++) {
    assert.equal(q.report({...job,slot,status:"working"}).code,200);
    tick(30000);
  }
  assert.equal(q.report({...job,slot,status:"testing"}).code,409);
  q.sweep();
  assert.equal(q.board(owner).asks[0].reason,"timeout");
});

test("single-slot service rotates owners and counts only jobs able to use a new slot", t=>{
  const {q,tick} = setup(t,{parallel:1});
  const first = q.submit(ask(1)).ask;
  q.submit(ask(2));
  tick(1);
  const other = q.submit(ask(3,{owner:"b"})).ask;
  const job = q.take({slot}).job;
  assert.equal(job.id,first.id);
  assert.equal(q.demand().waiting,2);
  assert.equal(q.demand().runnable,1);
  assert.equal(q.report({...job,slot,status:"testing"}).code,409);
  q.inspect({owner,id:job.id,action:"cancel"});
  assert.equal(q.take({slot}).job.id,other.id);
});

test("a service draining an active slot immediately returns one lease, never a third attempt", t=>{
  const {q}=setup(t);
  const {ask:row}=q.submit(ask(1));
  const first=q.take({slot}).job;
  const release={slot,id:row.id,lease:first.lease,status:"interrupted"};
  assert.equal(q.report(release).wake,true);
  assert.equal(q.board(owner).asks[0].status,"queued");
  const next=q.take({slot:"other-0"}).job;
  assert.equal(next.thread,first.thread);
  assert.notEqual(next.lease,first.lease);
  assert.equal(q.report(release).code,409);
  assert.equal(q.report({...release,slot:"other-0",lease:next.lease}).code,200);
  assert.equal(q.take({slot}).code,204);
  const result=q.board(owner).asks[0];
  assert.equal(result.attempt,2);
  assert.equal(result.status,"failed");
  assert.equal(result.reason,"interrupted");
});

test("an infrastructure outage blocks only that host and expires after one minute", t=>{
  const {q,tick}=setup(t);
  const row=q.submit(ask(1)).ask;
  const first=q.take({slot:"a.0"}).job;
  const report={id:row.id,slot:"a.0",lease:first.lease,status:"interrupted",reason:"login"};
  assert.equal(q.report({...report,lease:"e".repeat(48)}).code,409);
  assert.equal(q.take({slot:"a.1"}).code,204);
  assert.equal(q.report(report).code,200);
  assert.equal(q.take({slot:"a.1"}).code,503);
  const next=q.take({slot:"b.1"}).job;
  assert.equal(next.thread,row.thread);
  assert.equal(q.report({...report,slot:"b.1",lease:next.lease,reason:"capacity"}).code,200);
  assert.equal(q.board(owner).asks[0].reason,"capacity");
  tick(60001);
  assert.equal(q.take({slot:"a.1"}).code,204);
});

test("the keeper's lander claims a reviewed patch once, in order, and settles it", t => {
  const {q,tick} = setup(t);
  const finish = (n,extra) => {
    const made = q.submit(ask(n,extra)).ask, job = q.take({slot}).job;
    for (const status of ["reviewing","testing"]) q.report({...job,slot,status});
    assert.equal(q.report({...job,slot,...ready}).code,200);
    tick(10);
    return made;
  };
  assert.equal(q.release({owner,phase:"next"}).code,204);
  const first = finish(1), game = finish(2,{project:"rax"});
  assert.equal(q.release({owner:"b",phase:"next"}).code,204);
  assert.equal(q.release({owner,phase:"next",projects:[]}).code,400);
  assert.equal(q.release({owner,id:first.id,phase:"live"}).code,409);
  const claim = q.release({owner,phase:"next",projects:["rax"]});
  assert.deepEqual([claim.ask.id,claim.ask.status,claim.task,claim.patch],[game.id,"deploying",task,ready.patch]);
  // A lander that restarts mid-release is handed the same ask again.
  assert.equal(q.release({owner,phase:"next"}).ask.id,game.id);
  assert.equal(q.board(owner).active,1);
  assert.equal(q.board(owner).asks[0].status,"deploying");
  assert.equal(q.inspect({owner,id:game.id,action:"cancel"}).code,409);
  assert.equal(q.release({owner,id:game.id,phase:"failed",reason:"secret stderr"}).code,400);
  assert.equal(q.release({owner:"b",id:game.id,phase:"live"}).code,404);
  assert.equal(q.release({owner,id:game.id,phase:"ready"}).ask.status,"ready");
  assert.equal(q.release({owner,phase:"next",projects:["rax"]}).ask.id,game.id);
  assert.equal(q.release({owner,id:game.id,phase:"live"}).ask.status,"live");
  assert.equal(q.release({owner,id:game.id,phase:"live"}).code,409);
  assert.equal(q.inspect({owner,id:game.id,action:"patch"}).patch,ready.patch);
  assert.equal(q.release({owner,phase:"next"}).ask.id,first.id);
  assert.equal(q.release({owner,id:first.id,phase:"failed",reason:"stale"}).ask.reason,"stale");
  assert.equal(q.release({owner,phase:"next"}).code,204);
  assert.equal(q.board(owner).active,0);
  assert.doesNotMatch(JSON.stringify(q.board(owner)),/diff --git|Fix the/);
  // A proposal nobody landed for a day stays a proposal.
  const old = finish(3);
  tick(86400001);
  assert.equal(q.release({owner,phase:"next"}).code,204);
  assert.equal(q.inspect({owner,id:old.id,action:"status"}).ask.status,"ready");
});
