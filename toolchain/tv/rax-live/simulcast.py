"""Optional FLV fan-out on the relay host. No decoding or extra camera."""
from collections import deque
from threading import Condition, Thread
from time import monotonic
import sys
import ssl

import av

# A stalled service must not back up the camera or another service.
# At 6 Mbps keep at most a few seconds, even with an unusually large IDR.
MAX_BYTES = 3 * 1024 * 1024
MAX_PACKETS = 384


class Output:
    def __init__(self, name, target, streams):
        self.name = name
        self.target = target
        self.streams = streams
        self.pending = deque()
        self.size = 0
        self.changed = Condition()
        self.done = False
        self.wait_key = False
        self.sent = self.failures = self.overflows = 0
        self.video = self.audio = 0
        self.last_packet = 0
        self.last_video = self.last_audio = 0
        self.thread = Thread(target=self.write, daemon=True)

    @property
    def last_media(self):
        # A flowing soundtrack must not hide a frozen camera, or vice versa.
        return min(self.last_video, self.last_audio)

    def offer(self, packet):
        with self.changed:
            if len(self.pending) >= MAX_PACKETS or self.size + packet.size > MAX_BYTES:
                self.overflows += 1
                self.resync()
            if self.wait_key:
                if not (packet.stream.type == "video" and packet.is_keyframe
                        and packet.size <= MAX_BYTES):
                    return
                self.wait_key = False
            self.pending.append(packet)
            self.size += packet.size
            self.changed.notify()

    def resync(self):
        self.pending.clear()
        self.size = 0
        self.wait_key = True

    def take(self):
        with self.changed:
            self.changed.wait_for(lambda: self.pending or self.done)
            if not self.pending:
                return None
            packet = self.pending.popleft()
            self.size -= packet.size
            return packet

    def finish(self):
        with self.changed:
            self.done = True
            self.changed.notify_all()

    def write(self):
        while (packet := self.take()) is not None:
            try:
                options = {}
                if self.name == "instagram":
                    options = {"tls_verify": "1", "ca_file": ssl.get_default_verify_paths().cafile,
                               "flush_packets": "1", "flvflags": "no_duration_filesize"}
                with av.open(self.target, mode="w", format="flv", timeout=(5, 5), options=options) as out:
                    tracks = {s.index: out.add_stream_from_template(s) for s in self.streams}
                    # Both FLV and the dual-camera pipe use one millisecond clock
                    # for both tracks. Rebase both together on reconnect.
                    origin = packet.dts
                    while packet is not None:
                        # mux changes packet timestamps and stream ownership.
                        # Never mutate a packet shared with the other writer.
                        copy = av.Packet(bytes(packet))
                        copy.stream = tracks[packet.stream.index]
                        copy.time_base = packet.time_base
                        copy.dts = packet.dts - origin
                        copy.pts = packet.pts - origin
                        copy.duration = packet.duration
                        copy.is_keyframe = packet.is_keyframe
                        out.mux(copy)
                        self.sent += 1
                        self.video += packet.stream.type == "video"
                        self.audio += packet.stream.type == "audio"
                        self.last_packet = monotonic()
                        if packet.stream.type == "video":
                            self.last_video = self.last_packet
                        else:
                            self.last_audio = self.last_packet
                        packet = self.take()
                return
            except Exception:
                # Never log library exceptions, which can contain ingest keys.
                self.failures += 1
                if self.failures == 1 or self.failures % 30 == 0:
                    print(f"{self.name} disconnected, waiting for keyframe", file=sys.stderr)
                with self.changed:
                    self.resync()


def fanout(feed, targets):
    with av.open(feed, format="flv") as source:
        streams = list(source.streams)
        outputs = [Output(name, target, streams) for name, target in targets.items()]
        for output in outputs:
            output.thread.start()
        try:
            for packet in source.demux():
                if packet.dts is not None and packet.pts is not None:
                    for output in outputs:
                        output.offer(packet)
        finally:
            for output in outputs:
                output.finish()
            deadline = monotonic() + 12
            for output in outputs:
                output.thread.join(max(0, deadline - monotonic()))
                if output.thread.is_alive():
                    raise TimeoutError("Relay output did not close")
        return outputs
