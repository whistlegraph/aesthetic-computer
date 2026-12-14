import {fileURLToPath} from 'node:url';
import {bothNames} from './env.mjs';

// Bridge startup only needs process arguments, not the tool implementations.
export const SERVER_NAME='ac';
export const BROWSER_NAME='browser';
export function codexMcpArgs(cwd,environment={}) {
  return Object.entries(mcpConfig(cwd,environment).mcpServers).flatMap(([name,config])=>[
    '-c',`mcp_servers.${name}.command=${JSON.stringify(config.command)}`,
    '-c',`mcp_servers.${name}.args=${JSON.stringify(config.args)}`,
    ...Object.entries(config.env||{}).flatMap(([key,value])=>['-c',`mcp_servers.${name}.env.${key}=${JSON.stringify(value)}`]),
  ]);
}
export function mcpConfig(cwd,environment={}) {
  const env={...(process.versions.electron?{ELECTRON_RUN_AS_NODE:'1'}:{}),
    ...bothNames({AESEL_HARNESS_SOCKET:environment.AESEL_HARNESS_SOCKET}),
    ...(environment.AESEL_NATIVE_SESSION?{AESEL_NATIVE_SESSION:environment.AESEL_NATIVE_SESSION}:{})};
  const server=file=>({command:process.execPath,...(Object.keys(env).length?{env}:{}),
    args:[fileURLToPath(new URL(file,import.meta.url)),'--cwd',cwd]});
  // The carried browser (browser.mjs) takes no --cwd and none of the harness env.
  const browser={command:process.execPath,args:[fileURLToPath(new URL('./browser-mcp.mjs',import.meta.url))],
    ...(process.versions.electron?{env:{ELECTRON_RUN_AS_NODE:'1'}}:{})};
  const offline=(environment.AESEL_BROWSER??process.env.AESEL_BROWSER)==='off';
  return {mcpServers:{'aesel-media':server('./media-mcp.mjs'),[SERVER_NAME]:server('./tools.mjs'),...(offline?{}:{[BROWSER_NAME]:browser})}};
}
