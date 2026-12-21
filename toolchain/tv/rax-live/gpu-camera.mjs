// This side runs on the operator. The GPU speaks a tiny, fixed protocol.
// Only the operator ever opens a connection to the relay.
import { spawn } from "node:child_process";
import { EventEmitter } from "node:events";
import { createInterface } from "node:readline";
import { PassThrough } from "node:stream";
import { signChallenge } from "./live-sign.mjs";

function openRelay() {
  if (process.env.RAX_TV_ON_RELAY === "1") {
    return spawn(".venv/bin/python",["relay.py","live","confirm"],{
      cwd:new URL("./",import.meta.url),stdio:["pipe","pipe","ignore"],
    });
  }
  return spawn("ssh",["-T","-oBatchMode=yes","-oServerAliveInterval=5","-oServerAliveCountMax=2",
    "jasellite","cd ~/rax-live/toolchain/tv/rax-live && .venv/bin/python relay.py live confirm"],
    {stdio:["pipe","pipe","ignore"]});
}

export function bridgeCamera(source, {relay = openRelay, sign = signChallenge, now = Date.now, studio = false} = {}) {
  if (studio && relay === openRelay) throw Error("Studio needs its own relay");
  let platforms = [];
  const camera = new EventEmitter();
  let output, spool, signing = false, challengeAt = -Infinity, leaseAt = -Infinity, active = false;
  let watchdog, live = false, acknowledged = false;
  camera.connected = true;
  function finish(error) {
    if (!camera.connected) return;
    camera.connected = false;
    clearTimeout(watchdog);
    spool?.destroy();
    for (const stream of [source,output]) {
      if (!stream) continue;
      stream.stdin.destroy();
      stream.kill("SIGTERM");
    }
    camera.emit("exit",error ? 1 : 0);
  }
  function guard(stream) {
    for (const item of [stream,stream.stdin,stream.stdout,stream.stderr]) item?.on("error",()=>finish(true));
    stream.once("exit",()=>finish(true));
  }
  const fresh = () => active && now() - leaseAt < 4000;
  function send(data,callback) {
    if (camera.connected) source.stdin.write(JSON.stringify(data) + "\n",callback);
  }
  camera.send = (msg,cb) => {
    if (msg?.type !== "lease") return;
    leaseAt = now();
    active = msg.present === true;
    live = active && msg.live === true && (!studio || (acknowledged && platforms.length>0));
    send({type:"lease",present:active,live,...(studio && {platforms:live ? platforms : []})},cb);
  };
  // One signed spectator sends both the pose and the comments. The
  // controller reads TikTok, and the camera orders and paces delivery.
  camera.comment = message => {
    if (!fresh() || !live || !camera.connected || source.stdin.writableLength > 32768 ||
        typeof message?.user !== "string" || typeof message.text !== "string") return;
    const {user,text,hostId,commentId} = message;
    if (!user || user.length > 128 || !text || text.length > 280) return;
    const data = {type:"comment",user,text};
    if (message.join === true) Object.assign(data,{join:true,text:"+1 👋"});
    else if (typeof hostId==="string" && /^\d{12,22}$/.test(hostId) &&
             typeof commentId==="string" && /^\d{12,22}$/.test(commentId))
      Object.assign(data,{hostId,commentId});
    send(data);
  };
  camera.stop = () => finish(false);
  guard(source);

  createInterface({input:source.stderr}).on("line", async line => {
    if (!camera.connected || line.length > 256 || !line.startsWith("rax ")) return;
    try {
      const message = JSON.parse(line.slice(4));
      if (message?.type === "challenge") {
        const {nonce} = message;
        if (!fresh() || signing || now() - challengeAt < 1000 ||
            typeof nonce !== "string" || !/^[a-f0-9]{48}$/.test(nonce)) return;
        signing = true;
        challengeAt = now();
        const proof = await sign(nonce,"tiktok");
        signing = false;
        if (fresh()) send({type:"proof",nonce,proof});
      } else if (message?.type === "encoding") camera.emit("message",{type:"encoding"});
      else if (message?.type === "quality" && Number.isInteger(message.fps) &&
          message.fps >= 0 && message.fps <= 30 && ["ok","quiet","gap","peak"].includes(message.audio))
        camera.emit("message",{type:"quality",fps:message.fps,audio:message.audio});
      else if (message?.type === "chat" && ["off","waiting","incoming","lost"].includes(message.state))
        camera.emit("message",{type:"chat",state:message.state});
      else if (message?.type === "fault" &&
          ["host","audio","picture","stage","encoder","renderer","timeout","changed","camera"].includes(message.reason))
        camera.emit("message",{type:"fault",reason:message.reason});
      else if (message?.type === "receipt" && ["join","comment","host","voice"].includes(message.kind))
        camera.emit("message",{type:"receipt",kind:message.kind});
    } catch { finish(true); }
  });

  // Do not even open the private relay until the authenticated camera has
  // a video stream. Only the relay can acknowledge the first muxed packet.
  // A studio show carries two pictures in Matroska. Every other camera
  // sends one FLV picture with sound.
  function headerReady() {
    const size = studio ? 4 : 9;
    if (!camera.connected || output || source.stdout.readableLength < size) return;
    source.stdout.off("readable",headerReady);
    const header = source.stdout.read(size);
    if (!fresh() || (studio ? header.readUInt32BE(0) !== 0x1A45DFA3 :
        header.toString("ascii",0,3) !== "FLV" || header[3] !== 1 ||
        header[4] !== 5 || header.readUInt32BE(5) !== 9)) return finish(true);
    try {
      output = relay();
      guard(output);
      const receipt = createInterface({input:output.stdout});
      receipt.on("line",line => {
        if (!camera.connected) return;
        // During a handoff another destination can start before YouTube
        // acknowledges the first muxed packet. Keep the latest public set,
        // but never let a destination update acknowledge video.
        if (studio && line.length<=38 && line.startsWith("public ")) {
          const names=line.slice(7).split(" ");
          const allowed=["youtube","tiktok","twitch","instagram"];
          if (line==="public " || names.every(name=>allowed.includes(name))) {
            platforms=allowed.filter(name=>names.includes(name));
            return;
          }
        }
        if (acknowledged) return;
        if (line !== "rax video" || !fresh()) return finish(true);
        acknowledged=true;
        camera.emit("message",{type:"feeding"});
      });
      watchdog = setTimeout(()=>finish(true),20000).unref();
      source.stdout.on("data",()=>watchdog.refresh());
      // Opening SSH and RTMP can take longer than the stage watchdog. Keep
      // reading the encoder during the handshake. There is no fixed delay
      // once the relay is consuming data. Backpressure stays bounded.
      spool = new PassThrough({highWaterMark:2*1024*1024});
      spool.on("error",()=>finish(true));
      spool.pipe(output.stdin);
      spool.write(header);
      source.stdout.pipe(spool);
    } catch { finish(true); }
  }
  source.stdout.on("readable",headerReady);
  return camera;
}
