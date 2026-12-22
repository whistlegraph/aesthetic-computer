import { asleep, easePose, previewPose, rest } from './facecam-pose.mjs';
import { packPose } from './facecam-live.mjs';

// The command belongs to the keyboard or touch chat line, never to a remote
// agent, caption, replay, room message or URL. Visiting ~facecam only previews.
export const facecamCommand = text => /^\s*\/facecam\b/i.test(text);
export function facecamAddress(word) {
  const match = /^facecam(?::([a-z0-9-]{1,32}))?$/.exec(word);
  return match && {handle:match[1] || null};
}

// The signed-in player's choice on this device. Preview looks and people
// sharing the keyboard do not inherit anyone else's broadcast setting.
function facecamKey(member) {
  return member?.signedIn === true && member.handle ? 'rax:facecam:public:' + member.handle.toLowerCase() : null;
}

export function createFacecam({ announce, available, preview = false, canShare = () => false, publish }) {
  let session = null;
  const pose = {...rest};
  let last = 0;
  // An explicit mode keeps K on the puppet for this visit, including by
  // the trampoline. Only a public choice needs to survive the next visit.
  let key = null, mode = null;
  const willShare = () => mode === 'public' && !!canShare();

  function readPreference() {
    mode = null;
    try { if (key && localStorage.getItem(key) === '1') mode = 'public'; } catch {}
  }

  function identify(member) {
    const next = facecamKey(member);
    if (key === next) return;
    if (session) stop();
    key = next;
    readPreference();
  }

  function preferenceChanged(event) {
    if (!key || (event.key !== key && event.key !== null)) return;
    readPreference();
    // A different tab may revoke sharing, never start it.
    if (mode !== 'public' && session?.sharing) stop('Facecam off');
  }

  function remember(choice) {
    if (!key) return announce('Sign in to set your facecam default');
    const on = choice === 'public';
    if (!on && session?.sharing) {
      withdraw(session);
      session.sharing = false;
    }
    try {
      if (on) localStorage.setItem(key,'1');
      else localStorage.removeItem(key);
    } catch {
      if (!on) mode = 'private';
      return announce('Could not save facecam setting');
    }
    mode = choice;
    if (session && on && available() && canShare()) session.sharing = true;
    announce(on ? (session?.sharing ? 'Puppet live · K to stop' : 'K will share your puppet') : 'K is private');
  }

  function withdraw(run) {
    if (run.sent) publish(null);
    run.sent = false;
  }

  function stop(text) {
    const old = session;
    session = null;
    preview = false;
    if (old) {
      withdraw(old);
      clearTimeout(old.timeout);
      if (old.tick != null) {
        if (old.video.cancelVideoFrameCallback) old.video.cancelVideoFrameCallback(old.tick);
        else cancelAnimationFrame(old.tick);
      }
      old.worker?.terminate();
      old.stream?.getTracks().forEach(track => track.stop());
      old.video.srcObject = null;
      Object.assign(pose, rest);
      last = 0;
    }
    if (text) announce(text);
  }

  async function start(sharing) {
    if (!available()) return announce('Join Rax to use facecam');
    if (sharing && !canShare()) return announce('Sign in to share outside a ranked round');
    if (session) {
      if (!sharing) withdraw(session);
      session.sharing = sharing;
      announce(sharing ? 'Puppet live to spectators · K to stop' : 'Facecam private');
      return;
    }
    if (!navigator.mediaDevices?.getUserMedia || !globalThis.Worker ||
        !globalThis.OffscreenCanvas || !globalThis.createImageBitmap)
      return announce('Facecam needs a camera-enabled browser on HTTPS or localhost');
    const video = document.createElement('video');
    video.muted = true;
    video.playsInline = true;
    const fromPreview = preview;
    preview = false;
    const run = session = {video, at:-Infinity, target:asleep, ready:false, sharing, sentAt:-Infinity};
    const fail = text => {
      if (session !== run) return;
      stop(text);
      preview = fromPreview;
    };
    const deadline = ms => {
      clearTimeout(run.timeout);
      run.timeout = setTimeout(() => fail('Facecam timed out'), ms);
    };
    announce(sharing ? 'Share puppet with spectators · allow camera' : 'Facecam · allow camera access');
    try {
      const stream = await navigator.mediaDevices.getUserMedia({
        audio:false, video:{facingMode:'user', width:{ideal:960}, height:{ideal:720}, frameRate:{ideal:30,max:30}},
      });
      // Permission can arrive long after a stop, tab switch or second start.
      if (session !== run) {
        stream.getTracks().forEach(track => track.stop());
        return;
      }
      run.stream = stream;
      if (!available()) return stop();
      const track = stream.getVideoTracks()[0];
      track.addEventListener('ended', () => fail('Facecam disconnected'), {once:true});
      deadline(45000);
      video.srcObject = stream;
      await video.play();
      if (session !== run) return;
      announce('Loading face puppet');
      const worker = run.worker = new Worker(new URL('./facecam-worker.mjs', import.meta.url));
      let sentAt = -Infinity, frame = -1;
      const next = () => {
        run.tick = video.requestVideoFrameCallback
          ? video.requestVideoFrameCallback(sample)
          : requestAnimationFrame(sample);
      };
      // One bitmap in flight. Return to the newest video frame on each reply.
      async function sample(now, metadata) {
        if (session !== run) return;
        if (!available()) return stop();
        const number = metadata?.presentedFrames ?? (video.getVideoPlaybackQuality?.().totalVideoFrames || video.currentTime);
        if (now - sentAt < 28 || video.readyState < 2 || frame === number) return next();
        sentAt = now;
        frame = number;
        let image;
        try {
          image = await createImageBitmap(video);
          if (session !== run) return image.close();
          worker.postMessage({image, at:now}, [image]);
        } catch {
          image?.close();
          fail('Facecam lost the camera');
        }
      }
      worker.onerror = worker.onmessageerror = () => fail('Face tracker unavailable');
      worker.onmessage = ({data}) => {
        if (session !== run) return;
        if (data.error) return fail('Face tracker unavailable');
        if (data.ready) {
          run.ready = true;
          announce(run.sharing ? 'Puppet live to spectators · K to stop' :
            data.shoulders === false ? 'Facecam private · face only' :
            canShare() ? 'Private · /facecam live to share' : 'Facecam private · K or tap to stop');
        } else if (data.pose) {
          run.target = data.pose;
          run.at = performance.now();
          if (run.sharing) {
            if (!available() || !canShare()) return stop('Facecam off');
            if (run.at-run.sentAt >= 65) {
              run.sentAt = run.at;
              if (publish(packPose(data.pose))) run.sent = true;
            }
          }
        } else if (run.sent && performance.now()-run.at >= 240) {
          withdraw(run);
        }
        deadline(6000);
        next();
      };
    } catch (error) {
      fail(error?.name === 'NotAllowedError' ? 'Camera access denied' :
        error?.name === 'NotFoundError' ? 'No camera found' : 'Camera unavailable or busy');
    }
  }

  function showPreview() {
    stop();
    preview = true;
  }

  function command(text, trusted) {
    if (!facecamCommand(text)) return false;
    const action = text.trim().toLowerCase().slice(8).trim();
    if (!trusted) return true;
    if (action === 'off' || (!action && session)) stop('Facecam off');
    else if (action === 'preview') showPreview();
    else if (action === 'public' || action === 'private') remember(action);
    else if (!action || action === 'on' || action === 'live') void start(action === 'live' || (!action && willShare()));
    else announce('/facecam public, private, live, on, off or preview');
    return true;
  }

  function frame(now, still) {
    if (preview) return {state:'preview', publicK:willShare(), pose:still ? {...rest, smile:.8} : previewPose(now)};
    if (!session) return null;
    const seen = now - session.at < 240;
    easePose(pose, seen ? session.target : asleep, now - last);
    last = now;
    return {state:seen ? 'live' : session.ready ? 'search' : 'starting', pose, sharing:session.sharing};
  }

  return { stop, command, showPreview, frame, identify, preferenceChanged,
    get publicK() { return willShare(); },
    get ownsKey() { return !!mode || preview || !!session; },
    get capturing() { return !!session; }, get sharing() { return !!session?.sharing; } };
}
