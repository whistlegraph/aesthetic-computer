import {request} from 'node:http';
import {validateSettingsRequest} from './harness-contract.mjs';

export async function callSettings(args,{socket=process.env.AESEL_HARNESS_SOCKET}={}){
 validateSettingsRequest(args);
 if(!socket)throw Error('Aesel settings are unavailable outside a running session');
 return postControl(socket, '/settings', args, 10000);
}

export function listSurfaceTools() {
 return postControl(process.env.AESEL_HARNESS_SOCKET, '/surface/tools', {}, 2000);
}

export function callSurface(name, input, {signal} = {}) {
 return postControl(process.env.AESEL_HARNESS_SOCKET, '/surface/call', {name, input}, 60000, signal);
}

function postControl(socket, path, args, timeout, signal) {
 if (!socket) return Promise.reject(Error('Aesel session controls are unavailable'));
 return new Promise((resolve,reject)=>{
  const req=request({socketPath:socket,path,method:'POST',headers:{'Content-Type':'application/json'},timeout,signal},res=>{
   let body='';res.setEncoding('utf8');res.on('data',chunk=>{body+=chunk;if(body.length>65536)req.destroy(Error('Oversized session control response'));});
   res.on('end',()=>{try{const value=JSON.parse(body);if(res.statusCode!==200)throw Error(value.error||'Session control request failed');resolve(value);}catch(error){reject(error);}});
  });
  req.on('error',reject);req.on('timeout',()=>req.destroy(Error('Aesel session control timed out')));req.end(JSON.stringify(args));
 });
}

