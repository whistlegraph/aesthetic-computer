"""Segment the headset mic in memory and transcribe on a local Whisper server."""
from collections import deque
import array
import io
import json
import math
import queue
import threading
import urllib.request
import wave


class Captions:
    # The meter supplies 40 ms chunks of 16 kHz mono signed PCM.
    def __init__(self):
        self.jobs = queue.Queue(maxsize=8)
        self.results = queue.SimpleQueue()
        self.lead = deque(maxlen=5)
        self.phrase = []
        self.number = 0
        self.quiet = 0
        self.noise = -65
        self.closed = threading.Event()
        threading.Thread(target=self.work, daemon=True).start()

    def feed(self, pcm, db):
        floor = max(-62, min(-40, self.noise + 9))
        voice = db >= floor
        if not self.phrase and not voice:
            self.noise += 0.06 * (max(-80, db) - self.noise)
            self.lead.append(pcm)
            return
        if not self.phrase:
            self.number += 1
            self.phrase.extend(self.lead)
            self.lead.clear()
        self.phrase.append(pcm)
        self.quiet = 0 if voice else self.quiet + 1
        final = self.quiet >= 7 or len(self.phrase) >= 95
        partial = len(self.phrase) in (22, 46, 70) and self.jobs.empty()
        if len(self.phrase) >= 11 and (final or partial):
            try:
                self.jobs.put_nowait((self.number, final, b"".join(self.phrase)))
            except queue.Full:
                pass
        if final:
            self.phrase.clear()

    def work(self):
        while not self.closed.is_set():
            try:
                number, final, pcm = self.jobs.get(timeout=0.5)
            except queue.Empty:
                continue
            try:
                text = transcribe(pcm)
                if text:
                    self.results.put({"phrase": number, "final": final, "text": text})
            except (OSError, ValueError):
                continue


def transcribe(pcm):
    samples = array.array("h", pcm)
    peak = max(map(abs, samples), default=0)
    gain = min(6, 25000 / max(1, peak))
    data = array.array("h", (round(x * gain) for x in samples))
    buffer = io.BytesIO()
    with wave.open(buffer, "wb") as wav:
        wav.setparams((1, 2, 16000, 0, "NONE", ""))
        wav.writeframes(data.tobytes())
    boundary = "rax-whisper-audio"
    head = (f'--{boundary}\r\nContent-Disposition: form-data; name="file"; filename="mic.wav"\r\n'
            'Content-Type: audio/wav\r\n\r\n').encode()
    body = head + buffer.getvalue() + f"\r\n--{boundary}--\r\n".encode()
    request = urllib.request.Request("http://127.0.0.1:18791/inference", data=body,
                                     headers={"Content-Type": "multipart/form-data; boundary=" + boundary})
    with urllib.request.urlopen(request, timeout=4) as response:
        return " ".join(json.load(response).get("text", "").split())
