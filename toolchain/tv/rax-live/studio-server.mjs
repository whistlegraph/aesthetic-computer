// Run the studio and its publication gates on the relay. Standard output
// is a private, bidirectional SSH protocol. Only progress goes to stderr.
import { requests } from "./studio-bridge.mjs";
import { studioSession } from "./studio.mjs";
import { relayTwitch } from "./studio-twitch.mjs";
import { main, studioMinutes } from "./studio-control.mjs";
import { checkInstagram } from "./studio-instagram.mjs";

export function serverArgs(args) {
  const last=args.at(-1);
  const seatMode=last==="--instagram-producer" ? "producer" :
    last==="--instagram-seat" ? "api" : undefined;
  const instagram=last==="--instagram" || !!seatMode;
  const words=instagram ? args.slice(0,-1) : args;
  const options={instagram,words,...(seatMode && {seatMode})};
  if (words.length===2 && words[0]==="check" && words[1]==="--gpu")
    return {...options,minutes:0};
  if (words.length===3 && words[0]==="--publish" && words[2]==="--rent-gpu")
    return {...options,minutes:studioMinutes(words[1])};
  throw Error("Use check --gpu or --publish 45m --rent-gpu with one optional Instagram mode");
}

// The relay may request steps, never an account, window, URL or title.
// Only a validated RTMPS input crosses to the encoder. The grant stays put.
export function instagramProxy(seat) {
  const call=step=>seat.ask("ig-"+step);
  return {
    create:(_state,_save,validate)=>{validate();return call("create");},
    ready:()=>call("ready"),
    start:(_state,validate)=>{validate();return call("start");},
    sample:()=>call("sample"),
    comments:()=>call("comments"),
    end:()=>call("end")
  };
}

export async function serve(args,seat) {
  if (args.length===2 && args[0]==="recover" && studioSession(args[1])) {
    if (await seat.ask("recovery")!==args[1]) throw Error("Wrong recovery session");
    seat.instagram=instagramProxy(seat);
    await main(["server-recover",args[1]],seat);
    return seat.ask("finished");
  }
  const {instagram,minutes,words,seatMode}=serverArgs(args);
  const settings=await seat.ask("setup");
  if (minutes!==settings.minutes || instagram!==settings.instagram ||
      seatMode!==settings.seatMode) throw Error("Wrong session");
  seat.brand=settings.brand;
  seat.twitch=await relayTwitch();
  if (seat.twitch) {
    const {metadata,verifiedKey}=await seat.twitch.preflight();
    console.error("Twitch Helix verified. Metadata "+(metadata?"enabled":"unchanged")+
      ". Saved stream key "+(verifiedKey?"verified.":"checked by channel ID."));
  } else console.error("Twitch uses its saved RTMPS key. No Helix grant configured.");
  if (!minutes) console.error("TikTok uses its saved input and LIVE Center if a preview needs confirmation.");
  if (seatMode) seat.instagram=instagramProxy(seat);
  if (instagram && !seatMode && !minutes) await checkInstagram("api");
  if (instagram) process.env.RAX_TV_INSTAGRAM=seatMode || "api";
  else delete process.env.RAX_TV_INSTAGRAM;
  if (seat.signal.aborted) throw Error("Disconnected");
  await main(words,seat);
  await seat.ask("finished");
}

if (import.meta.main) {
  console.log=console.error;
  const seat=requests(process.stdin,process.stdout);
  try {
    process.umask(0o077);
    await serve(process.argv.slice(2),seat);
  } catch {
    console.error("Server studio did not finish. Check account access, relay and session state.");
    process.exitCode=1;
  } finally {
    seat.close();
    process.stdin.destroy();
  }
}
