// Runs as a disposable, unprivileged user on the Droplet. SSH stdout carries
// only FFmpeg bytes. The camera's ordinary output and browser logs are private.
import { fork } from "node:child_process";
import { createInterface } from "node:readline";

if (import.meta.main) {
  const relayChat = process.argv[2] === "relay";
  const studio = process.argv[2] === "studio";
  const camera = fork(new URL("./full-client.mjs",import.meta.url),["live"],{
    stdio:["ignore","ignore","ignore","ipc",1],
    env:{
      HOME:process.env.HOME, PATH:process.env.PATH,
      RAX_TV_FOLLOW:"1", RAX_TV_GPU:"1", RAX_TV_YOUTUBE:"0",
      RAX_TV_DENSITY:process.argv[3] === "720" ? "720" : "auto", RAX_TV_FPS:"30",
      RAX_TV_GPU_STUDIO:studio ? "1" : "0",
      RAX_TV_UNATTENDED:!studio && process.argv.includes("--unattended") ? "1" : "0",
      RAX_TV_UNTIL_CUT:studio && process.argv.at(-1)==="--until-cut" ? "1" : "0",
      // A studio show sends portrait and landscape pictures in one Matroska pipe.
      RAX_TV_WIDE:studio ? "1" : "0",
      RAX_TV_CHAT:relayChat ? "relay" : studio || process.argv[2] === "off" ? "off" : "incoming",
    },
  });
  camera.on("message",msg => {
    if (["challenge","encoding","chat","quality","receipt","fault"].includes(msg?.type))
      process.stderr.write("rax " + JSON.stringify(msg) + "\n");
  });
  const stop = () => camera.kill("SIGTERM");
  const commands = createInterface({input:process.stdin});
  commands.on("line",line => {
    try {
      if (line.length > (relayChat ? 4096 : 512)) return stop();
      const message = JSON.parse(line);
      if (!camera.connected || !(["proof","lease"].includes(message.type) ||
          (relayChat && message.type === "comment"))) return stop();
      camera.send(message,error=>{if(error) stop();});
    } catch { stop(); }
  });
  commands.once("close",stop);
  process.once("SIGTERM",stop);
  process.once("SIGHUP",stop);
  camera.once("exit",code => process.exit(code ?? 1));
}
