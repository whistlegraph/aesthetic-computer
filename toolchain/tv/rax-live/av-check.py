"""Private loopback decoder and timing analysis for av-check.mjs. No stream keys."""
from pathlib import Path
import json
import math
import sys
import time
import subprocess
import av

def ms():
    return time.time_ns() / 1_000_000

def receive(folder, port, playout=False):
    # Bind to the loopback interface only. Use a real RTMP handshake and
    # decode H.264 + AAC in order, without a playback buffer or extra B frames.
    url = "rtmp://127.0.0.1:%d/live/calibration" % int(port)
    listen = ["ffmpeg","-hide_banner","-nostdin","-loglevel","fatal","-copyts",
              "-listen","1","-timeout","10","-probesize","65536","-analyzeduration","80000",
              "-fpsprobesize","2","-i",url,"-c","copy","-flush_packets","1",
              "-flvflags","no_duration_filesize","-f","flv","pipe:1"]
    if playout:
        # Tee the same RTMP packets into a growing fragmented MP4. delay_moov
        # preserves the 21 ms AAC lead when the video starts at nonzero DTS.
        listen = listen[:listen.index("-c")] + ["-map","0:v:0","-map","0:a:0","-c","copy","-f","tee",
            "[f=flv:flvflags=no_duration_filesize:flush_packets=1]pipe:1|"
            "[f=mp4:movflags=delay_moov+default_base_moof:frag_duration=125000:flush_packets=1]stream/feed.mp4"]
    with subprocess.Popen(listen,stdout=subprocess.PIPE,bufsize=0,cwd=folder) as listener, \
            av.open(listener.stdout, mode="r", format="flv",
                    container_options={"fpsprobesize":"2","analyzeduration":"80000"}) as source, \
            av.open(str(folder / "received.flv"), mode="w", format="flv") as sink:
        streams = {s.index: sink.add_stream_from_template(s) for s in source.streams}
        video, audio = [], []
        for s in source.streams.video:
            s.codec_context.thread_type = "SLICE"
            s.codec_context.thread_count = 3
        try:
            for packet in source.demux():
                if packet.dts is None:
                    continue
                for frame in packet.decode():
                    seen = ms()
                    if frame.time is None:
                        continue
                    if isinstance(frame, av.VideoFrame):
                        if frame.format.name not in ("yuv420p", "yuvj420p"):
                            raise RuntimeError("Expected 8 bit video")
                        stride = frame.planes[0].line_size
                        y = memoryview(frame.planes[0])
                        # 20 bits of wall time, sent inside the picture so
                        # repeated frames and capture pauses are observable.
                        clock = sum((y[32*stride + 84 + n*8] > 128) << n for n in range(20))
                        flash = int(y[32*stride + 32] > 128)
                        marked = int(y[32*stride + 72] > 192 and y[32*stride + 246] < 64)
                        video.append([frame.time*1000,seen,clock,flash,marked])
                    elif isinstance(frame, av.AudioFrame):
                        if frame.sample_rate != 48000 or len(frame.layout.channels) != 2:
                            raise RuntimeError("Expected 48 kHz stereo")
                        audio.append([frame.time*1000,seen,frame.samples])
                packet.stream = streams[packet.stream.index]
                sink.mux(packet)
        except (av.error.EOFError, av.error.OSError):
            # A stopped camera closes the live socket without a file trailer.
            if not video or not audio:
                raise
        (folder/"decode.json").write_text(json.dumps(dict(video=video,audio=audio)))
    print("Decoded %d pictures and %d stereo blocks" % (len(video),len(audio)), flush=True)

if __name__ == "__main__" and sys.argv[1] == "receive":
    receive(Path(sys.argv[2]),sys.argv[3],"--playout" in sys.argv)

def cues(pcm,sound):
    # Cross-correlate with the exact Web Audio waveform. Recover its
    # time within the packet, even across millisecond timestamp rounding.
    import numpy as np
    from scipy.signal import fftconvolve, find_peaks
    t = np.arange(2400)/48000
    chirp = np.sin(np.pi*np.arange(2400)/2400)**2*np.sin(2*np.pi*(2700*t+50000*t**2))
    response = fftconvolve(pcm.mean(axis=0),chirp[::-1],mode="valid")/(chirp@chirp)
    clicks,_ = find_peaks(response,distance=36000,height=.04)
    block_start = np.cumsum(sound[:,2])-sound[:,2]
    clicks = clicks[clicks < block_start[-1]+sound[-1,2]]
    idx = np.searchsorted(block_start,clicks,side="right")-1
    return sound[idx,0]+(clicks-block_start[idx])/48, sound[idx,1]

def peri(data):
    import numpy as np
    return [round(float(n),2) for n in np.percentile(data,[0,50,95,99,100])]

def speaker(folder, live=False):
    import numpy as np
    screen = json.loads((folder/"screen.json").read_text())
    visual = np.asarray(screen.pop("flashes"))
    with av.open(str(folder/"speaker.nut")) as source:
        blocks = list(source.decode(audio=0))
    if not blocks or any(f.sample_rate != 48000 or len(f.layout.channels)!=2 for f in blocks):
        raise RuntimeError("Expected stereo from the private speaker")
    pts = np.asarray([[f.time*1000,0,f.samples] for f in blocks])
    pcm = np.concatenate([f.to_ndarray().reshape((-1,2)) for f in blocks]).T.astype(float)/32768
    audible,_ = cues(pcm,pts)
    if len(visual)<3 or len(visual)!=len(audible):
        raise RuntimeError("Expected matched flashes and chirps in the virtual speaker test")
    delta = audible-visual[:,1]
    screen.update(pairs=len(delta),audio_minus_picture_ms=peri(delta),abs_sync_ms=peri(np.abs(delta)),
                  clipped_samples=int(np.sum(np.abs(pcm)>=1)),stereo=bool(np.any(pcm[0]!=pcm[1])))
    rows, header = np.c_[visual[:,0],delta], "picture_ms,speaker_minus_expected_display_ms"
    if live:
        # Recover each flash's clock in the browser. Match it to the exact
        # source event, even when the first visible frame was a little late.
        wall = np.rint(visual[:,1])
        stamps = wall-(wall-visual[:,2])%(1<<20)
        marks = np.array(json.loads((folder.parent/"source.json").read_text())["markers"])
        actual = marks[np.argmin(np.abs(stamps[:,None]-marks),axis=1)]
        if len(np.unique(actual)) != len(actual) or np.max(np.abs(actual-stamps)) > 150:
            raise RuntimeError("No unambiguous source clock for live playback")
        display_ms, speaker_ms = visual[:,1]-actual, audible-actual
        if np.min(display_ms)<=0 or np.min(speaker_ms)<=0:
            raise RuntimeError("Invalid playback latency")
        screen.update(flash_to_display_ms=peri(display_ms),chirp_to_speaker_ms=peri(speaker_ms))
        rows = np.c_[rows,display_ms,speaker_ms]
        header += ",flash_to_display_ms,chirp_to_speaker_ms"
    np.savetxt(folder/"playback.csv",rows,fmt="%.2f",delimiter=",",header=header,comments="")
    (folder/"playback.json").write_text(json.dumps(screen,indent=2)+"\n")
    print(json.dumps(screen))
    # Keep the speaker and sync measurements even on a dropped picture.
    if not screen["totalVideoFrames"] or screen["droppedVideoFrames"] or screen["waits"]:
        raise SystemExit("Playback stall or dropped picture")
    if screen["abs_sync_ms"][2]>50 or not screen["stereo"] or screen["clipped_samples"]:
        raise SystemExit("Check speaker sync and signal")

def voice_match(folder):
    # The presence of a chat receipt alone cannot prove an audible line.
    # Match the neutral fixture against the decoded mix, after spatial gain,
    # harmony, encoding and the loopback relay have all taken effect.
    import numpy as np
    def band(path):
        samples = subprocess.check_output([
            "ffmpeg","-v","error","-nostdin","-threads","1","-i",str(path),
            "-vn","-t","12","-ac","1","-ar","8000","-af","highpass=f=200,lowpass=f=3000",
            "-f","f32le","pipe:1"])
        return np.frombuffer(samples,dtype="<f4").astype("f8")
    x,y = band(folder/"reference.mp3"),band(folder/"received.flv")
    if not len(y)>len(x)>800:
        raise RuntimeError("Missing relay voice test audio")
    size = 1 << (len(x)+len(y)-1).bit_length()
    cross = np.fft.irfft(np.fft.rfft(y,size)*np.fft.rfft(x[::-1],size),size)[len(x)-1:len(y)]
    energy = np.r_[0,np.cumsum(y*y)]
    cross /= np.sqrt(np.maximum(1e-8,np.dot(x,x)*(energy[len(x):]-energy[:-len(x)])))
    offset = int(np.argmax(abs(cross)))
    return dict(correlation=round(float(cross[offset]),4),start_ms=round(offset/8,2))

def analyze(folder):
    import numpy as np
    record = json.loads((folder/"source.json").read_text())
    raw = json.loads((folder/"decode.json").read_text())
    video = np.array(raw["video"])
    sound = np.array(raw["audio"])
    with av.open(str(folder/"received.flv")) as source:
        video_stream = source.streams.video[0]
        dimensions = [video_stream.width, video_stream.height]
        blocks = [frame.to_ndarray() for frame in source.decode(audio=0)]
    pcm = np.concatenate(blocks,axis=1)
    if pcm.shape[0] != 2:
        raise RuntimeError("Expected stereo")
    def db(level):
        return round(20*math.log10(max(float(level),1e-10)),2)
    durations = np.diff(video[:,0])
    frame_ms = 1000/30
    vstart, vend = video[0,0], video[-1,0]+frame_ms
    astart, aend = sound[0,0], sound[-1,0]+sound[-1,2]/48
    health=[e["text"] for e in record["events"] if e["text"].startswith("Camera ") and " fps, audio " in e["text"]]
    result = dict(size=dimensions, video_frames=len(video), seconds=round((vend-vstart)/1000,3),
        camera_reports=len(health), audio_gap_reports=sum(row.endswith(" gap") for row in health),
        fps=round(1000/np.mean(durations),3), audio_blocks=len(sound), samples=pcm.shape[1],
        video_pts_delta_ms=peri(durations), audio_pts_delta_ms=peri(np.diff(sound[:,0])),
        audio_end_minus_video_ms=round(aend-vend,2),
        video_pts_gaps=int(np.sum(np.abs(durations-frame_ms)>1)),
        audio_pts_gaps=int(np.sum(np.abs(np.diff(sound[:,0])-sound[:-1,2]/48)>1)),
        decoder_video_ms=peri(np.diff(video[:,1])), decoder_audio_ms=peri(np.diff(sound[:,1])),
        dbfs_peak=db(np.max(np.abs(pcm))), dbfs_rms=db(np.sqrt(np.mean(pcm**2))),
        clipped_samples=int(np.sum(np.abs(pcm)>=1)),
        silent_blocks=int(sum(np.max(np.abs(samples))<1/32768 for samples in blocks)),
        stereo_difference_rms_dbfs=db(np.sqrt(np.mean((pcm[0]-pcm[1])**2))))
    if not record["clean"]:
        audio_pts,audio_seen = cues(pcm,sound)
        age = (np.rint(video[:,1]) - video[:,2]) % (1<<20)
        stamps = np.rint(video[:,1])-age
        # The pre-roll and reconnect flyover have no probe. Count any
        # mid-show outage against the fresh frame rate, but never interpret
        # unmarked game pixels as an actual source timestamp.
        valid = age < 10000
        if video.shape[1] > 4:
            valid &= video[:,4] == 1
        if not np.any(valid):
            raise RuntimeError("No readable picture clock")
        first = int(np.flatnonzero(valid)[0])
        flashes = np.flatnonzero((np.diff(video[:,3],prepend=0)>0) & valid)
        markers = np.array(record["markers"])
        pairs, matched, paired = [], set(), set()
        if len(audio_pts) == 0 or len(markers) == 0:
            raise RuntimeError("No audio markers")
        for idx in flashes:
            actual = markers[np.argmin(np.abs(markers-stamps[idx]))]
            closest = int(np.argmin(np.abs(audio_pts-video[idx,0])))
            delta = audio_pts[closest]-video[idx,0]
            if abs(stamps[idx]-actual)>135 or abs(delta)>510 or closest in matched or actual in paired:
                continue
            paired.add(actual)
            matched.add(closest)
            pairs.append([video[idx,0],delta,video[idx,1]-actual,audio_seen[closest]-actual])
        if not pairs:
            raise RuntimeError("No matched flashes and chirps")
        pairs=np.asarray(pairs)
        steps = np.diff(stamps[valid])
        # Exclude the incomplete end edges of a live disconnect from the
        # expected cue count. Every in-range missed cue is still reported.
        expected = markers[(markers >= stamps[valid][0]) & (markers <= stamps[valid][-1]-135)]
        # Timestamp intervals name the output clock. Embedded stamps reveal
        # repeated pictures even when the encoded PTS cadence is perfect.
        result.update(marker_count=len(markers),flashes=len(flashes),chirps=len(audio_pts),pairs=len(pairs),
            audio_minus_picture_ms=peri(pairs[:,1]), abs_sync_ms=peri(np.abs(pairs[:,1])),
            flash_to_decoder_ms=peri(pairs[:,2]), chirp_to_decoder_ms=peri(pairs[:,3]),
            missing_markers=len(set(expected)-paired), complete_markers=len(expected),
            prefix_without_clock=first, missing_clock=int(np.sum(~valid[first:])),
            capture_to_decoder_ms=peri(age[valid]),
            repeated=int(np.sum(steps==0)), backwards=int(np.sum(steps<0)),
            gaps_over_100ms=int(np.sum(steps>100)), source_step_ms=peri(steps),
            effective_fps=round(1000*(1+np.sum(steps>0))/(vend-video[first,0]),3))
        np.savetxt(folder/"markers.csv",pairs,fmt="%.2f",delimiter=",",
            header="picture_ms,audio_minus_picture_ms,flash_to_decoder_ms,chirp_to_decoder_ms",comments="")
    if record.get("chat"):
        result["receipts"] = record["receipts"]
        result["relay_voice"] = voice_match(folder)
    if record.get("playout"):
        player = json.loads((folder/"player"/"playback.json").read_text())
        result["player"] = player
    (folder/"summary.json").write_text(json.dumps(result,indent=2)+"\n")
    print(json.dumps(result))
    return result

def check(report):
    # Local regression thresholds for the moving test scene. A real game
    # may have long periods of intentional silence.
    failures=[]
    if "relay_voice" in report and (abs(report["relay_voice"]["correlation"])<.25 or
            sorted(report["receipts"]) != ["comment","host","join","voice"]):
        failures.append("relay chat or voice")
    for field in ("video_pts_gaps","audio_pts_gaps","clipped_samples","silent_blocks",
                  "audio_gap_reports","backwards","missing_clock","missing_markers","gaps_over_100ms"):
        if report.get(field):
            failures.append(field)
    if abs(report["fps"]-30)>.05 or report.get("effective_fps",30)<29.5:
        failures.append("fresh frame rate")
    if report["stereo_difference_rms_dbfs"]<-85:
        failures.append("stereo")
    if "pairs" in report:
        if report["pairs"]<4 or report["abs_sync_ms"][2]>1000/30:
            failures.append("A/V sync")
        if report["chirp_to_decoder_ms"][1]>700:
            failures.append("audio latency")
    if "player" in report:
        player = report["player"]
        if player["waits"] or player["droppedVideoFrames"] or player["pairs"] < report["complete_markers"]:
            failures.append("browser continuity")
        if player["abs_sync_ms"][2] > 50 or player["clipped_samples"] or not player["stereo"]:
            failures.append("speaker output")
    if failures:
        raise SystemExit("Outside target: "+", ".join(failures))

if __name__ == "__main__" and sys.argv[1] == "analyze":
    report=analyze(Path(sys.argv[2]))
    if "--check" in sys.argv[3:]:
        check(report)

if __name__ == "__main__" and sys.argv[1] == "speaker":
    speaker(Path(sys.argv[2]),"--live" in sys.argv)
