// The game can render anywhere from 30 to 120 fps. Sample by the camera's
// clock, so a change in render rate never changes the sound-to-picture delay.
export function broadcastTiming(width) {
  if (width < 720) return {audioMs:150,pictureMs:150,blendMs:120};
  // The compositor timestamps the larger canvas about half an output
  // frame later. Keep sound and transitions on the same clock at both sizes.
  return {audioMs:188,pictureMs:width >= 1080 ? 138 : 156,blendMs:65};
}

// Give the quiet Rax mix ~12 dB of broadcast gain. The stereo limiter keeps
// 3 dB of headroom for AAC. Compensate its 5 ms lookahead on the media clock.
export const broadcastAudioFilter = "alimiter=level_in=4:limit=0.7:attack=5:release=150:level=false:latency=true";

// Apply after the startup probe. 720p has fewer than half the pixels of
// full HD. Save transport capacity while preserving audio and cadence.
export function videoRates(width, fps, follow) {
  if (follow && width === 720 && fps === 30) return ["3000k","3000k","4500k"];
  if (fps === 60 || width >= 720) return ["6000k","6000k","9000k"];
  return ["3500k","4000k","5500k"];
}

export function cameraFrames(delayMs, fps=30) {
  const frames = [];
  let last;
  return {
    clear() { frames.length = 0; last = undefined; },
    push(picture,at) {
      if (!Number.isFinite(at) || at < (frames.at(-1)?.at ?? -Infinity)) return;
      frames.push({picture,at});
      // Preserve enough history for a short encoder stall, bounded even on
      // a fast source. Don't skip to the newest frame to empty the queue.
      while (frames.length > 120 || at-frames[0].at > 950) frames.shift();
    },
    take(due) {
      const target = due-delayMs;
      while (frames.length>1 && Math.abs(frames[1].at-target) <= Math.abs(frames[0].at-target))
        frames.shift();
      // Prefer a fresh sample to a repeat when both straddle the target
      // within roughly half an output frame. Don't jump ahead on a stall.
      if (frames.length>1 && frames[0].picture === last && frames[0].at<target &&
          frames[1].at-target <= 550/fps) frames.shift();
      last = frames[0]?.picture;
      return last;
    },
  };
}
