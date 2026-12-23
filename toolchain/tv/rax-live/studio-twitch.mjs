// Optional broadcaster grant on the relay. The RTMPS input stays in its
// existing private file. A missing grant permits key-only operation. A
// present but invalid grant must fail before the operator asks for a GPU.
import { readFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { parseEnv } from "node:util";
import { relayGrant } from "./studio-twitch-login.mjs";

const login="whistlegraph";
function check(ok) {if(!ok)throw Error("Check the Whistlegraph Twitch account and relay input");}

export async function relayTwitch(vault=process.env.AC_VAULT ||
    join(homedir(),"aesthetic-computer/aesthetic-computer-vault")) {
  const raw=await readFile(join(vault,"whistlegraph/twitch.env"),"utf8")
    .catch(e=>{if(e.code!=="ENOENT")throw e;});
  const {WHISTLEGRAPH_TWITCH_CLIENT_ID:clientId,WHISTLEGRAPH_TWITCH_USER_TOKEN:token}=parseEnv(raw||"");
  const pair=(clientId || token) ? {clientId,token} : await relayGrant();
  if(!pair)return;
  const input=JSON.parse(await readFile(join(homedir(),".config/rax-live/twitch-whistlegraph-rax.json"),"utf8"));
  check(Array.isArray(input) && input.length===2);
  return twitchClient({...pair,key:input[1]});
}

export async function twitchClient({clientId,token,key},request=fetch,now=Date.now) {
  check(clientId && token && typeof key==="string");
  const id=/^live_([1-9][0-9]{0,13})_[a-zA-Z0-9_-]{10,180}$/.exec(key)?.[1];
  check(id);
  let checkedAt,scopes,category;
  async function validate() {
    const response=await request("https://id.twitch.tv/oauth2/validate",{
      headers:{Authorization:"OAuth "+token},redirect:"error",signal:AbortSignal.timeout(7500)});
    check(response.ok);
    const grant=await response.json();
    check(grant.user_id===id && grant.login===login && grant.client_id===clientId &&
      Array.isArray(grant.scopes) && grant.expires_in>0);
    scopes=new Set(grant.scopes);
    checkedAt=now();
  }
  async function call(path,params,body){
    if(now()-checkedAt>=55*60000)await validate();
    const res=await request("https://api.twitch.tv/helix/"+path+"?"+new URLSearchParams(params),{
      method:body?"PATCH":"GET",redirect:"error",signal:AbortSignal.timeout(8000),
      headers:{"Client-Id":clientId,Authorization:"Bearer "+token,...(body && {"Content-Type":"application/json"})},
      ...(body && {body:JSON.stringify(body)})});
    if(body){check(res.status===204);return;}
    check(res.ok);
    const {data}=await res.json();
    check(Array.isArray(data) && data.length<=1);
    return data[0];
  }
  await validate();
  const canManage=()=>scopes.has("channel:manage:broadcast") || scopes.has("user:edit:broadcast");
  const owner={broadcaster_id:id};
  async function sample(){
    const stream=await call("streams",{user_id:id});
    if(!stream)return null;
    check(stream.user_id===id && stream.user_login===login && stream.type==="live");
    return {viewers:stream.viewer_count};
  }
  async function preflight(){
    check(await sample()===null);
    const verify=scopes.has("channel:read:stream_key");
    if(verify) check((await call("streams/key",owner))?.stream_key===key);
    if(canManage()){
      const game=await call("games",{name:"Art"});
      check(game?.name==="Art" && /^[1-9][0-9]*$/.test(game.id));
      category=game.id;
    }
    return {metadata:canManage(),verifiedKey:verify};
  }
  async function update({title,tags}){
    if(!canManage())return false;
    check(category && typeof title==="string" && title.length>0 && title.length<=140 &&
      Array.isArray(tags) && tags.length<=10 && tags.every(tag=>/^[a-zA-Z0-9]{1,25}$/.test(tag)));
    check(await sample()===null && canManage());
    await call("channels",owner,{title,tags,game_id:category});
    const row=await call("channels",owner);
    check(row?.broadcaster_id===id && row.broadcaster_login===login && row.title===title &&
      row.game_id===category && Array.isArray(row.tags) && tags.every(tag=>row.tags.includes(tag)));
    return true;
  }
  async function status(){
    const live=await sample();
    const row=await call("channels",owner);
    check(row?.broadcaster_id===id && row.broadcaster_login===login);
    return {helix:true,metadata:canManage(),live:!!live,viewers:live?.viewers??null,
      title:row.title,category:row.game_name,tags:row.tags};
  }
  return {sample,preflight,update,status};
}

if(import.meta.main){
  try {
    check(process.argv.length===3 && process.argv[2]==="status");
    const client=await relayTwitch();
    console.log(JSON.stringify(client ? await client.status() : {helix:false,metadata:false}));
  } catch {console.error("Check Whistlegraph's Twitch grant and channel.");process.exitCode=1;}
}
