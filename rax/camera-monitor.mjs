// A camera monitor is a room panel. Its pixels come from this renderer or an Oven tape.
const width = 192,
  height = 108;
const codePattern = /^![a-z0-9]{1,18}$/i;
export function cameraMonitor(panels, game, command) {
  const surface = new OffscreenCanvas(width, height);
  const ctx = surface.getContext('2d', { willReadFrequently: true });
  let video,
    code = '',
    picture,
    next = 0,
    notice = '',
    noticeUntil = 0,
    visible = false,
    generation = 0;
  let blanks = 0,
    frameArchive,
    archiveRequest,
    decoding = false,
    frameCtx,
    decoded = 0;
  // Some Linux video drivers play sound and advance the decoder but return black on canvas readback.
  // The posted tape has the exact source frames. Keep their playhead on the Oven video's clock.
  async function loadFrames(media) {
    const request = (archiveRequest = new AbortController());
    try {
      const response = await fetch('https://aesthetic.computer/media/tapes/' + code.slice(1) + '.zip', {
        signal: request.signal,
      });
      if (!response.ok) return;
      await import('./jszip.js');
      const zip = await window.JSZip.loadAsync(await response.arrayBuffer());
      if (!zip.file('camera.json') || video !== media) return;
      const slate = JSON.parse(await zip.file('camera.json').async('string'));
      if (slate.version === 1 && slate.fps === 30) frameArchive = zip;
    } catch {
      /* Other tapes may only have a baked movie. */
    }
  }
  async function readFrame(media) {
    const index = Math.floor(media.currentTime * 30);
    const frame = frameArchive.file('frame-' + String(index).padStart(5, '0') + '.png');
    if (!frame || decoding) return;
    decoding = true;
    try {
      const bitmap = await createImageBitmap(await frame.async('blob'));
      try {
        if (video !== media) return;
        frameCtx ??= new OffscreenCanvas(width, height).getContext('2d', { willReadFrequently: true });
        frameCtx.drawImage(bitmap, 0, 0, width, height);
        picture = frameCtx.getImageData(0, 0, width, height);
        decoded++;
      } finally {
        bitmap.close();
      }
    } catch {
      if (video === media) status('Tape frame unavailable');
    } finally {
      decoding = false;
    }
  }
  function status(text) {
    notice = text;
    noticeUntil = performance.now() + 6000;
  }
  const panel = panels.mount({
    id: 'episode-monitor',
    label: 'Camera OS',
    x: 3.4,
    y: 1.9,
    z: -3,
    yaw: 0,
    w: 3.2,
    h: 2.22,
    cols: width,
    rows: 134,
    deep: 0.12,
    piece: {
      paint({ screen, wipe, ink, write }) {
        wipe(11, 16, 24);
        if (picture) screen.pixels.set(picture.data);
        ink(170, 241, 206).write(
          performance.now() < noticeUntil ? notice.slice(0, 31) : code || 'Live camera',
          { x: 4, y: 110 },
        );
        for (const [x, label] of [
          [4, 'View'],
          [35, 'Slow'],
          [68, 'Rec 4s'],
          [116, 'Edit'],
          [149, video && !video.paused && !video.muted ? 'Pause' : 'Play'],
        ])
          ink(255, 255, 255).write(label, { x, y: 122 });
      },
      act({ event }) {
        if (!event.is('touch') || event.device === 'remote' || event.y < 120) return;
        if (event.x < 35) command('watch');
        else if (event.x < 68) command('slow');
        else if (event.x < 116) command('clip 4');
        else if (event.x < 149) command('splice');
        else if (video) {
          if (video.paused || video.muted) {
            video.muted = false;
            void video.play().catch(() => status('Press Play again'));
          } else video.pause();
        }
      },
    },
  });
  panel.hidden = true;
  function release() {
    if (video) {
      video.pause();
      video.removeAttribute('src');
      video.load();
      video = null;
    }
    archiveRequest?.abort();
    archiveRequest = null;
    frameArchive = null;
    frameCtx = null;
    decoded = 0;
    blanks = 0;
    picture = null;
  }
  function open() {
    if (!code || video || !visible) return;
    const media = (video = document.createElement('video')),
      n = generation;
    media.crossOrigin = 'anonymous';
    media.playsInline = true;
    media.muted = true;
    media.loop = true;
    media.onloadeddata = () => {
      if (n !== generation || media !== video) return;
      // Linux compositors can also return a stale, non-black texture.
      if (/Linux/i.test(navigator.platform) && !archiveRequest) void loadFrames(media);
      void media.play().catch(() => status('Press Play'));
    };
    const deadline = performance.now() + 180000;
    media.onerror = () => {
      if (n !== generation || media !== video) return;
      if (performance.now() >= deadline) { status('Oven video unavailable'); return; }
      status('Waiting for Oven');
      setTimeout(() => { if (media === video && visible) media.load(); }, 10000);
    };
    media.src =
      'https://at-blobs-aesthetic-computer.sfo3.digitaloceanspaces.com/tapes/' + code.slice(1) + '.mp4';
    media.load();
  }
  return {
    panel,
    status,
    diagnostics() {
      return {
        code,
        visible,
        frames: panel.frame,
        time: video?.currentTime,
        sourceFrames: !!frameArchive,
        decoded,
        notice,
      };
    },
    setTape(value) {
      if (value && !codePattern.test(value)) throw Error('Enter a !tape code');
      generation++;
      release();
      code = value || '';
      open();
    },
    show(on) {
      panel.hidden = !on;
      if (visible === on) return;
      visible = on;
      if (on) open();
      else release();
    },
    sample(now, near, inside) {
      if (!visible || !near || now < next) return;
      next = now + (inside ? 50 : 125);
      if (video && video.readyState < 2) return;
      if (frameArchive && video) {
        void readFrame(video);
        return;
      }
      try {
        ctx.drawImage(video || game, 0, 0, width, height);
        picture = ctx.getImageData(0, 0, width, height);
        if (video && !archiveRequest) {
          const px = picture.data;
          let lit = false;
          for (let i = 0; i < px.length; i += 64)
            if (px[i] + px[i + 1] + px[i + 2] > 12) {
              lit = true;
              break;
            }
          blanks = lit ? 0 : blanks + 1;
          if (blanks >= 3) void loadFrames(video);
        }
      } catch {
        status('Picture unavailable');
      }
    },
  };
}
