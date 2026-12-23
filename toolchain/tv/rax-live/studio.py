"""Route one or two Rax cameras to isolated platform writers."""
import json
import os
from pathlib import Path
import re
import sys
from urllib.parse import urlsplit
from time import monotonic, time

import av
from relay import config, exclusive_relay, youtube_target, read_target
from simulcast import Output


def without_youtube(directory):
    """A show can leave YouTube out. Its marker is in place before the relay starts."""
    return (directory / "no-youtube").is_file()


def targets(directory):
    result = {}
    if (directory / "youtube.once").is_file():
        # A missing or malformed per-show key must never select the saved key.
        if without_youtube(directory):
            raise ValueError("Conflicting YouTube mode")
        url = read_target(directory / "youtube.json")
        if not re.fullmatch(r"rtmps://[ab]\.rtmps\.youtube\.com(?::443)?/live2/[\w-]{10,160}", url, re.ASCII):
            raise ValueError("Unexpected YouTube input")
        result["youtube"] = url
    elif not without_youtube(directory):
        result["youtube"] = youtube_target("youtube-whistlegraph-rax.json")
    saved = (directory / "saved-inputs").is_file()
    keyfile = config.with_name("twitch-whistlegraph-rax.json") if saved else directory / "twitch.json"
    if keyfile.exists():
        url = read_target(keyfile)
        if not re.fullmatch(
                r"rtmps://ingest\.global-contribute\.live-video\.net:443/app/"
                r"live_[0-9]{1,14}_[a-zA-Z0-9_-]{10,180}", url):
            raise ValueError("Unexpected Twitch destination")
        result["twitch"] = url
    producer = config if saved else directory / "tiktok" / "key.json"
    if producer.exists():
        url = read_target(producer)
        endpoint = urlsplit(url)
        if (endpoint.scheme != "rtmps" or endpoint.hostname != urlsplit(read_target(config)).hostname
                or not endpoint.path.split("/")[-1].startswith("stream-")):
            raise ValueError("Unexpected TikTok input")
        result["tiktok"] = url
    return result


def live_targets(directory, destinations):
    if without_youtube(directory):
        if set(destinations) != {"twitch", "tiktok"}:
            sys.exit("Both studio inputs are required.")
    elif set(destinations) != {"youtube", "twitch", "tiktok"}:
        sys.exit("All three studio inputs are required.")
    if (directory / "stop").exists():
        sys.exit("The show is over.")
    return destinations


def instagram_target(directory):
    """Consume a single private handoff after the operator has opened a preview."""
    path = directory / "instagram.go"
    try:
        url = read_target(path)
        if not re.fullmatch(r"rtmps://(?:live-upload\.instagram\.com|edgetee-upload-[a-z0-9-]{1,63}\.xx\.fbcdn\.net):443/rtmp/"
                            r"[A-Za-z0-9_-][A-Za-z0-9_.-]{4,255}(?:\?[A-Za-z0-9_.=%&~+:/-]{1,2048})?", url):
            raise ValueError("Unexpected Instagram input")
        return url
    finally:
        path.unlink(missing_ok=True)


def publicly_live(directory, name):
    marker = directory / (name + ".public")
    if name != "instagram":
        return marker.is_file()
    # Instagram status is reconfirmed by the operator. Expire the badge if
    # its session goes stale while the other writers are still healthy.
    try:
        return 0 <= time() - marker.stat().st_mtime < 45
    except OSError:
        return False


def health(directory, outputs):
    now = monotonic()
    summary = {"at": int(time() * 1000)}
    for name, output in outputs.items():
        video = next(s for s in output.streams if s.type == "video")
        summary[name] = dict(video=output.video, audio=output.audio,
                             width=video.width, height=video.height,
                             failures=output.failures, overflows=output.overflows,
                             age=round(now-output.last_media, 2) if output.last_media else None)
    temp = directory / "health.tmp"
    temp.write_text(json.dumps(summary)+"\n")
    temp.replace(directory / "health")


def tracks(source, dual):
    video, audio = source.streams.video, source.streams.audio
    if len(video) != (2 if dual else 1) or len(audio) != 1 or len(source.streams) != len(video) + 1:
        raise ValueError("Unexpected camera tracks")
    if dual:
        # Match by actual dimensions. Stream ordering can change on remux.
        by_size = {(s.width, s.height): s for s in video}
        if (set(by_size) != {(720, 1280), (1280, 720)} or
                any(s.codec_context.name != "h264" or s.codec_context.has_b_frames for s in video) or
                audio[0].codec_context.name != "aac" or audio[0].channels != 2 or audio[0].rate != 48000 or
                any(s.time_base.numerator != 1 or s.time_base.denominator != 1000 for s in source.streams)):
            raise ValueError("Expected synchronized portrait and landscape cameras")
        tall, wide = by_size[720, 1280], by_size[1280, 720]
    else:
        tall = wide = video[0]
    return {name: (tall if name == "tiktok" else wide, audio[0])
            for name in ("youtube", "twitch", "tiktok")}


def send(feed, directory, destinations, *, dual=False):
    outputs = {}
    probe = {"fpsprobesize": "2", "analyzeduration": "80000"}
    with av.open(feed, format="matroska" if dual else "flv", buffer_size=4096, container_options=probe) as source:
        routes = tracks(source, dual)
        instagram = dual and (directory / "instagram.enabled").is_file()
        if instagram:
            routes["instagram"] = routes["tiktok"]

        def add(name, target=None):
            writer = Output(name, target or destinations[name], routes[name])
            writer.thread.start()
            outputs[name] = writer

        if "youtube" in destinations:
            add("youtube")
        # At initial connection keep the AAC lead-in. A later destination
        # must instead wait for the next independently decodable picture.
        for platform in ("twitch", "tiktok"):
            if platform in destinations and (directory / (platform+".go")).is_file():
                add(platform)
        last_health = 0
        confirmed, public = False, ""
        try:
            for packet in source.demux():
                # Matroska only stores presentation timestamps. The demuxer
                # can leave DTS unset on the opening keyframe of each track.
                # The VPS encoder disables B frames, so decode order is exact.
                if dual and packet.stream.type == "video" and packet.pts is not None:
                    if packet.dts is None:
                        packet.dts = packet.pts
                    elif packet.dts != packet.pts:
                        raise ValueError("Unexpected reordered camera frames")
                if packet.dts is None or packet.pts is None:
                    continue
                if packet.stream.type == "video" and packet.is_keyframe:
                    if (directory / "stop").exists():
                        break
                    for platform in ("twitch", "tiktok"):
                        if (platform in destinations and platform not in outputs and
                                routes[platform][0].index == packet.stream.index and
                                (directory / (platform+".go")).is_file()):
                            add(platform)
                    # Join at the next portrait IDR. A bad optional handoff or
                    # a platform outage must leave the primary outputs alone.
                    if instagram and routes["instagram"][0].index == packet.stream.index:
                        if (directory / "instagram.stop").exists():
                            instagram = False
                            if "instagram" in outputs:
                                outputs.pop("instagram").finish()
                        elif "instagram" not in outputs and (directory / "instagram.go").is_file():
                            try:
                                add("instagram", instagram_target(directory))
                            except (Exception, SystemExit):
                                instagram = False
                                print("Instagram input unavailable", file=sys.stderr)
                for name, output in outputs.items():
                    if packet.stream.type == "audio" or routes[name][0].index == packet.stream.index:
                        output.offer(packet)
                # YouTube opens first. Without it the first output to open does.
                first = next(iter(outputs.values()), None)
                if not confirmed and first and first.video and first.audio:
                    print("rax video", flush=True)
                    confirmed = True
                now = monotonic()
                if now - last_health >= 1:
                    health(directory, outputs)
                    last_health = now
                    ready = " ".join(name for name, out in outputs.items()
                                     if out.video and out.audio and now-out.last_media < 3
                                     and publicly_live(directory, name))
                    if ready != public:
                        public = ready
                        print("public " + public, flush=True)
        finally:
            for output in outputs.values():
                output.finish()
            deadline = monotonic() + 12
            for output in outputs.values():
                output.thread.join(max(0, deadline - monotonic()))
                if output.thread.is_alive():
                    raise TimeoutError("Relay did not close")
            health(directory, outputs)
    return outputs


if __name__ == "__main__":
    os.umask(0o077)
    try:
        directory = Path.cwd()
        if directory.stat().st_mode & 0o077:
            sys.exit("A private session directory is required.")
        destinations = targets(directory)
        with exclusive_relay():
            if sys.argv[1:] == ["check"]:
                print("Studio ready:", ", ".join(destinations))
            elif sys.argv[1:] in (["live"], ["live", "--dual"]):
                dual = sys.argv[1:] == ["live", "--dual"]
                if dual and not (directory / "saved-inputs").is_file():
                    sys.exit("VPS show requires the saved inputs.")
                send(sys.stdin.buffer, directory, live_targets(directory, destinations), dual=dual)
            else:
                sys.exit("Expected check or live.")
    except Exception:
        sys.exit("Studio relay unavailable. Destination details suppressed.")
