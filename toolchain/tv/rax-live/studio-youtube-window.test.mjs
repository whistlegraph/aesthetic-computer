import assert from "node:assert/strict";
import test from "node:test";
import {listenYoutubeWindow,newChatRows,visibleChatRows} from "./studio-youtube-window.mjs";

test("a new chat window ignores its initial rows, re-renders and late messages",()=>{
  let now=60000;
  const read=newChatRows(()=>now);
  const line=(id,at)=>({id,at,user:"test",text:"a new message",extra:"discard"});
  const first=line("history",null);
  assert.deepEqual(read([first]),[]);
  now+=150;
  const next=line("first",now);
  assert.deepEqual(read([first,line("old",1000),next,line("future",now+12000),next]),
    [{source:"youtube",id:"first",user:next.user,text:next.text,at:now}]);
  assert.deepEqual(read([first,next]),[]);
  const unstamped=line("late arrival",null);
  now+=3000;
  assert.deepEqual(read([unstamped]),[{source:"youtube",id:unstamped.id,user:"test",text:unstamped.text,at:now}]);
  const reconnect=newChatRows(()=>now);
  assert.deepEqual(reconnect([first,next,unstamped]),[]);
  assert.deepEqual(reconnect([next,line("before reconnect",now-10)]),[]);
});

test("only visible, ordinary, named messages on the chat list can enter the game",t=>{
  const sample={id:"message-1",data:{timestampUsec:"103400000"},
    getClientRects:()=>[{}],hasAttribute:()=>false,
    querySelector:name=>name==="#author-name"?{textContent:" @test "}:
      {childNodes:[{nodeName:"#text",textContent:"hi "},{nodeName:"IMG",alt:"👋"}]}};
  const list={querySelectorAll:selector=>{
    assert.equal(selector,"yt-live-chat-text-message-renderer");
    return [sample,{...sample,id:""},{...sample,hidden:true},{...sample,hasAttribute:()=>true},
      {...sample,getClientRects:()=>[]},{...sample,querySelector:()=>null}];
  }};
  const old=globalThis.document;
  t.after(()=>{if(old===undefined)delete globalThis.document;else globalThis.document=old;});
  globalThis.document={querySelector:q=>q.endsWith("#items") ? list : null};
  assert.deepEqual(visibleChatRows(),[{user:"@test",text:"hi 👋",id:"message-1",at:103400}]);
  globalThis.document.querySelector=()=>null;
  assert.equal(visibleChatRows(),null);
});

test("the window never opens for another owner's broadcast or another input",async()=>{
  const event={id:"testvideo01",channelId:"our-channel",streamId:"our-stream"};
  const item={id:event.id,snippet:{channelId:event.channelId},contentDetails:{boundStreamId:event.streamId},
    status:{lifeCycleStatus:"live",privacyStatus:"public"}};
  for(const patch of [{id:"other"},{snippet:{}},{contentDetails:{}},{status:{lifeCycleStatus:"complete",privacyStatus:"public"}},
    {status:{lifeCycleStatus:"live",privacyStatus:"unlisted"}}]){
    const controller=new AbortController();
    const reports=[];
    const api=async()=>({items:[{...item,...patch}]});
    await listenYoutubeWindow(api,event,()=>assert.fail(),s=>{reports.push(s);controller.abort()},controller.signal);
    assert.deepEqual(reports,["lost"]);
  }
  await assert.rejects(listenYoutubeWindow(()=>assert.fail(),{id:"invalid"},null,null,AbortSignal.abort()));
});
