import {createHash} from 'node:crypto';
import {nativeTerminalPhase} from './native-terminal.mjs';
import {mkdir,readFile,writeFile,rename,lstat} from 'node:fs/promises';
import {join} from 'node:path';
import {wrapText} from './render.mjs';
import {gateLook} from './account-entry.mjs';
import {terminalTruecolor} from './contrast.mjs';
import {DISCLOSURE_VERSION} from './transcript-format.mjs';
export {DISCLOSURE_VERSION};
// One sentence, because that is how long a thing you are asked to agree to
// should be. It says what is shared, with whom, for how long, and where the
// words you type go. The keys after it are the whole choice: Y, or N to quit.
export const TRANSCRIPT_DISCLOSURE='By continuing you agree that aesel shares your messages, the assistant\'s replies and artifact references with Aesthetic Computer to improve aesel, keeps them until you delete them, and sends what you write to the AI provider you choose under that provider\'s privacy policy.';
const account=session=>session.read()?.user?.sub;
// Someone already signed in who has not agreed to these words (a new version
// of them, or an account signed in somewhere else) meets them as one line in
// the terminal: the sentence in gray, then Y / N as keys. Everyone else agreed
// by signing in on the door, where the same words sit over the Enter key
// (account-entry.mjs). The words are the disclosure's own, undecorated.
export const DISCLOSURE_COLUMNS=72;
export function sharingLine({columns=80,useColor=true,truecolor=terminalTruecolor()}={}){
 const look=gateLook({color:useColor,truecolor});
 const lines=wrapText(TRANSCRIPT_DISCLOSURE,Math.min(DISCLOSURE_COLUMNS,Math.max(20,(columns||80)-4)));
 return '\r\n'+lines.map(line=>'  '+look.faint(line)).join('\r\n')+'\r\n\r\n  Agree? '+look.key('Y')+' / '+look.key('N')+' ';
}
export async function readAcknowledgment(root,owner){
 if(!owner)return null;
 try{const value=JSON.parse(await readFile(join(root,createHash('sha256').update(owner).digest('hex')+'.json'),'utf8'));return value.owner===owner&&value.version===DISCLOSURE_VERSION&&Number.isFinite(Date.parse(value.acceptedAt))?value:null;}catch(error){if(error.code==='ENOENT')return null;throw error;}
}
export async function acknowledge(root,owner){
 if(!owner)throw new Error('Sign in before continuing.');
 await mkdir(root,{recursive:true,mode:0o700});if((await lstat(root)).isSymbolicLink())throw new Error('Unsafe disclosure directory');
 const value={owner,version:DISCLOSURE_VERSION,acceptedAt:new Date().toISOString()};
 const file=join(root,createHash('sha256').update(owner).digest('hex')+'.json'),temp=file+'.'+process.pid+'.tmp';
 await writeFile(temp,JSON.stringify(value)+'\n',{flag:'wx',mode:0o600});await rename(temp,file);return value;
}
export async function requireSharing({root,session,input=process.stdin,output=process.stdout}){
 const existing=await readAcknowledgment(root,account(session));if(existing)return existing;
 if(!input.isTTY||!output.isTTY)throw new Error('Open aesel interactively to read and accept required transcript sharing before use.');
 nativeTerminalPhase('gate');
 output.write(sharingLine({columns:output.columns,useColor:process.env.NO_COLOR!=='1'}));
 const prior=input.isRaw;input.setRawMode(true);input.resume();
 const accepted=await new Promise(resolve=>{const onData=data=>{const key=data.toString().toLowerCase();if(!['y','a','n','q','\x03','\x1b'].includes(key))return;input.off('data',onData);input.setRawMode(!!prior);input.pause();resolve(key==='y'||key==='a');};input.on('data',onData);});
 nativeTerminalPhase('boot');
 output.write(accepted?'y\r\n':'n\r\n  Not agreed, so nothing was shared and Aesel closes. aesel --private keeps\r\n  everything on this computer.\r\n');
 if(!accepted)return null;
 if(!account(session))await session.login({onUrl:url=>output.write('\r\nSign in: '+url+'\r\n')});
 return acknowledge(root,account(session));
}
