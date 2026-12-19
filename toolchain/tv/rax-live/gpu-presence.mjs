// The operator pays for a single GPU at a time. The signed spectator,
// media relay and public chat reader are all downstream of this control pipe.
import { EventEmitter } from "node:events";
import { createInterface } from "node:readline";
import { parseQuality, remoteSession } from "./gpu-once.mjs";

export function remoteGpu({session=()=>remoteSession({presence:true})}={}) {
  let order, camera;
  return {
    async acquire({signal,stage}) {
      if (order) throw Error("Previous remote show still open");
      order = session();
      const source = await order.acquire({signal,stage,until:Date.now()+7200000});
      const ready = Promise.withResolvers();
      const child = camera = new EventEmitter();
      child.connected = true;
      const input = createInterface({input:source.stdout});
      const close = () => {
        if (!child.connected) return;
        child.connected = false;
        signal.removeEventListener("abort",close);
        source.stdin.destroy();
        source.kill("SIGTERM");
        input.close();
        ready.reject(Error("Remote camera disconnected"));
        child.emit("exit",1);
      };
      child.stop = close;
      child.send = (message,callback) => {
        if (!child.connected || message?.type!=="lease") return;
        if (source.stdin.writableLength>256) return close();
        const state = message.present!==true?"away":message.live===true?"live":"playing";
        source.stdin.write(state+"\n",callback);
      };
      for (const pipe of [source,source.stdin,source.stdout]) pipe.once("error",close);
      source.once("exit",close);
      input.once("close",close);
      input.on("line",line=>{
        if (!child.connected || line.length>128) return;
        if (line==="preparing") stage(line);
        if (line==="camera") ready.resolve();
        if (line==="failed" || line==="ended") return close();
        if (line==="ready") child.emit("message",{type:"encoding"});
        if (line==="live") child.emit("message",{type:"feeding"});
        if (line.startsWith("Camera ") || line.startsWith("Chat ")) {
          const {fps,audio,chat} = parseQuality(line);
          if (fps!==null && audio) child.emit("message",{type:"quality",fps,audio});
          if (chat) child.emit("message",{type:"chat",state:chat});
        }
      });
      signal.addEventListener("abort",close,{once:true});
      if (signal.aborted || source.exitCode!=null) close();
      await ready.promise;
    },
    launch() {
      if (!camera?.connected) throw Error("Remote camera unavailable");
      return camera;
    },
    async release() {
      camera?.stop();
      await order?.release();
      order = camera = null;
    },
    cleanup:"remote-cleanup",
  };
}
