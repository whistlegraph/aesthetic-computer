import {readFileSync} from 'node:fs';
import {homedir} from 'node:os';
import {join} from 'node:path';
import {parseEnv} from 'node:util';
export function openRouterKey({env=process.env,home=homedir()}={}){
  if(env.OPENROUTER_API_KEY)return env.OPENROUTER_API_KEY;
  for(const file of ['.config/aesthetic-computer/openrouter.env','.config/aesthetic-computer/jev.env']){
    try{const key=parseEnv(readFileSync(join(home,file),'utf8')).OPENROUTER_API_KEY;if(key)return key;}catch{}
  }
  return '';
}

export const OPENAI_KEY_FILE='~/.config/aesthetic-computer/openai.env';
export const OPENAI_KEY_MISSING=`No OpenAI key: set OPENAI_API_KEY, or put OPENAI_API_KEY=… in ${OPENAI_KEY_FILE}`;
// The person's own OpenAI key: the environment first, then openai.env.
// OPENAI_ACCOUNT=NAME (from either place) prefers OPENAI_API_KEY_NAME, so one
// machine can hold more than one account's key.
export function openAIKey({env=process.env,home=homedir()}={}){
  let file={};
  try{file=parseEnv(readFileSync(join(home,'.config/aesthetic-computer/openai.env'),'utf8'));}catch{}
  const account=String(env.OPENAI_ACCOUNT||file.OPENAI_ACCOUNT||'').trim().toUpperCase().replace(/[^A-Z0-9]+/g,'_');
  const named=account?`OPENAI_API_KEY_${account}`:'';
  return (named&&(env[named]||file[named]))||env.OPENAI_API_KEY||file.OPENAI_API_KEY||'';
}

// The bring-your-own-key backends this machine can pay for: OpenRouter's
// `open` when there is an OpenRouter key, OpenAI's `openai` when there is an
// OpenAI key. `open` stays first, so someone who already uses OpenRouter
// sees no change.
export function ownKeyBackends(options={}){
  return [...(openRouterKey(options)?['open']:[]),...(openAIKey(options)?['openai']:[])];
}
