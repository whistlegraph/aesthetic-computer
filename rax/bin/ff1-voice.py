#!/usr/bin/env python3
"""Local BlackShark speech for one signed-in Rax FF1 development session.

Run with ff1-voice from the FF1's dev directory. No server, audio files or
credentials are created. Only completed Aesel requests leave the game.
"""
from contextlib import suppress
from pathlib import Path
import argparse
import json
import math
import os
import select
import subprocess
import time
import urllib.request
import wave

import sherpa_onnx
import numpy as np
import websocket

HERE = Path(__file__).resolve().parent
FRAME = 1280  # 40 ms, mono s16le, 16 kHz


class QuietSpeech:
    """Optional local second pass for short, quiet utterances only."""
    def __init__(self, path):
        import _pywhispercpp as w
        self.w = w
        self.ctx = w.whisper_init_from_file_with_params(str(path), w.whisper_context_default_params())
        self.params = p = w.whisper_full_default_params(w.WHISPER_SAMPLING_GREEDY)
        p.no_context = p.no_timestamps = p.single_segment = p.suppress_nst = True
        p.print_progress = p.print_realtime = p.print_timestamps = False
        p.temperature_inc = 0
        p.n_threads = 4
        p.language = 'en'

    def read(self, pcm):
        samples = np.frombuffer(pcm, dtype='<i2').astype(np.float32)
        samples /= max(1, np.abs(samples).max()) * 1.25
        w = self.w
        if w.whisper_full(self.ctx, self.params, samples, samples.size):
            return ''
        return ' '.join(w.whisper_full_get_segment_text(self.ctx, i).decode(errors='replace')
                        for i in range(w.whisper_full_n_segments(self.ctx))).strip().lower()


class Recognizer:
    """Incremental captions, with one final line after the speech endpoint."""
    def __init__(self):
        path = HERE / 'ggml-base.en.bin'
        self.quiet = QuietSpeech(path) if path.is_file() else None
        model = HERE / 'zipformer'
        self.engine = sherpa_onnx.OnlineRecognizer.from_transducer(
            tokens=str(model / 'tokens.txt'), encoder=str(model / 'encoder.onnx'),
            decoder=str(model / 'decoder.onnx'), joiner=str(model / 'joiner.onnx'),
            enable_endpoint_detection=True, rule2_min_trailing_silence=1.4,
            rule3_min_utterance_length=60, decoding_method='modified_beam_search',
            num_threads=2)
        self.reset()

    def reset(self):
        self.stream = self.engine.create_stream()
        self.last = ''
        self.envelope = .001
        self.above_floor = 0
        self.phrase = bytearray()
        self.peak = 0
        self.stream.accept_waveform(16000, np.zeros(3200, dtype=np.float32))

    def feed(self, pcm):
        samples = np.frombuffer(pcm, dtype='<i2').astype(np.float32) / 32768
        db = 10 * math.log10(max(1e-12, float(np.mean(samples * samples))))
        self.peak = max(self.peak, min(8, max(0, math.ceil(8 * (db + 72) / 36))))
        self.above_floor += int(db >= -70)
        if self.quiet and self.phrase is not None:
            if db > -38 or len(self.phrase) >= 12 * 32000:
                self.phrase = None
            else:
                self.phrase.extend(pcm)
        # Only adjust the ASR copy. Fast attack prevents clipping on a loud
        # syllable, with a one-second release between words.
        self.envelope = max(float(np.abs(samples).max()), self.envelope * .96)
        gain = min(128., .85 / max(.00001, self.envelope))
        self.stream.accept_waveform(16000, samples * gain)
        if not self.engine.is_ready(self.stream):
            return
        self.engine.decode_stream(self.stream)
        text = self.engine.get_result(self.stream).strip().lower()
        final = self.engine.is_endpoint(self.stream)
        # Suppress noise-only guesses without gating consonants out of the audio.
        if self.above_floor < 3:
            text = ''
        if final:
            if text and self.phrase and self.above_floor >= 5:
                # The streaming model often hears a whispered "easel" as
                # "chisel". Recheck the unmodified signal, without a prompt.
                second = self.quiet.read(self.phrase)
                if second and (second.startswith(('easel', 'aesel')) or
                               not text.startswith(('easel', 'aesel'))):
                    text = second
            self.phrase = bytearray()
            self.above_floor = 0
            self.engine.reset(self.stream)
        if text and (text != self.last or final):
            self.last = '' if final else text
            return dict(text=text, final=final)
        if final:
            self.last = ''


class PageChanged(Exception):
    pass


class Game:
    def __init__(self, port, start, check):
        with urllib.request.urlopen(f'http://127.0.0.1:{port}/json/list', timeout=2) as response:
            page, = [p for p in json.load(response) if p['type'] == 'page'
                     and p['url'].startswith('https://rax.ac/')]
        self.socket = websocket.create_connection(
            f"ws://127.0.0.1:{port}/devtools/page/{page['id']}", timeout=3, suppress_origin=True)
        self.seq = 0
        self.check = check
        self.state = None
        self.attach(start)
        if not self.ref:
            raise RuntimeError('Active signed-in Rax microphone session required')

    def attach(self, start, resume=None, previous=None):
        options = json.dumps(dict(start=start, check=self.check, resume=resume, previous=previous))
        self.ref = self.call('Runtime.evaluate', expression="location.origin === 'https://rax.ac' && window.raxFF1Voice?.(" + options + ")").get('objectId')

    def reconnect(self):
        # Only the original tab, after verifying a fresh grant. A reload
        # discards partial speech and never extends the ten-minute timer.
        last = self.state or {}
        for _ in range(12):
            time.sleep(1)
            with suppress(PageChanged):
                self.attach(last.get('enabled', False), last.get('deadline'), last.get('page'))
                if self.ref:
                    return self.step()
        return None

    def call(self, method, **params):
        self.seq += 1
        self.socket.send(json.dumps(dict(id=self.seq, method=method, params=dict(params, awaitPromise=True))))
        while True:
            message = json.loads(self.socket.recv())
            if message.get('id') == self.seq:
                if 'error' in message or 'exceptionDetails' in message['result']:
                    raise PageChanged('Rax session unavailable')
                return message['result']['result']

    def step(self, **data):
        state = self.call('Runtime.callFunctionOn', objectId=self.ref, returnByValue=True,
                          functionDeclaration='function(data){return this(data)}',
                          arguments=[dict(value=data)]).get('value')
        if state and state.get('leaving'):
            raise PageChanged()
        self.state = state
        return self.state


def device(kind):
    rows = subprocess.check_output(['pactl', 'list', 'short', kind], text=True)
    prefix = 'alsa_input.usb-' if kind == 'sources' else 'alsa_output.usb-'
    name, = [row.split()[1] for row in rows.splitlines()
             if row.split()[1].startswith(prefix) and 'blackshark' in row.lower()]
    return name


def listen(game, model, check):
    source, sink = device('sources'), device('sinks')
    model.reset()
    # A dedicated loopback keeps sidetone off the TV and independent of ASR
    # latency. Never allow Pulse to move it to another device on unplug.
    monitor = subprocess.check_output([
        'pactl', 'load-module', 'module-loopback', 'source=' + source, 'sink=' + sink,
        'latency_msec=12', 'source_dont_move=true', 'sink_dont_move=true',
        'sink_input_properties=media.name=Rax-sidetone'], text=True).strip()
    try:
        with subprocess.Popen(['parec', '--device=' + source, '--raw', '--format=s16le',
                               '--channels=1', '--rate=16000', '--latency-msec=40',
                               '--client-name=Rax Aesel'], stdout=subprocess.PIPE, bufsize=0) as mic:
            try:
                buf = bytearray()
                next_poll = 0
                while True:
                    if not select.select([mic.stdout], [], [], .75)[0]:
                        return game.step(error=True)
                    chunk = os.read(mic.stdout.fileno(), FRAME - len(buf))
                    if not chunk:
                        return game.step(error=True)
                    buf.extend(chunk)
                    if len(buf) < FRAME:
                        continue
                    words = model.feed(bytes(buf))
                    buf.clear()
                    now = time.monotonic()
                    if now < next_poll and not words:
                        continue
                    next_poll = now + .12
                    state = game.step(level=model.peak, **(words or {}))
                    model.peak = 0
                    if not state or not state['enabled']:
                        return state
                    if state['result']:
                        print('Recognition:', state['result'], flush=True)
                    if check and state['result'] == 'status':
                        return None
            finally:
                mic.terminate()
    finally:
        subprocess.run(['pactl', 'unload-module', monitor], timeout=2)
        model.reset()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('port', type=int)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--start', action='store_true')
    mode.add_argument('--check', action='store_true', help='Only allow Aesel status')
    mode.add_argument('--fixture', help='Check a synthetic status WAV without opening the mic')
    args = parser.parse_args()
    import signal
    def stop(*_):
        raise SystemExit(0)
    signal.signal(signal.SIGTERM, stop)
    model = Recognizer()
    game = Game(args.port, bool(args.start or args.check or args.fixture), bool(args.check or args.fixture))
    try:
        if args.fixture:
            with wave.open(args.fixture) as wav:
                assert wav.getparams()[:3] == (1, 2, 16000)
                data = wav.readframes(wav.getnframes()) + bytes(65 * FRAME)
            for i in range(0, len(data) - FRAME + 1, FRAME):
                words = model.feed(data[i:i + FRAME])
                if words and game.step(**words)['result'] == 'status':
                    print('Synthetic status sent')
                    return
            raise RuntimeError('Synthetic status was not recognized')
        state = game.step()
        while state:
            try:
                if state['enabled']:
                    print('Mic on', flush=True)
                    try:
                        state = listen(game, model, args.check)
                    except (ValueError, subprocess.CalledProcessError):
                        state = game.step(error=True)
                    print('Mic off', flush=True)
                else:
                    time.sleep(.2)
                    state = game.step()
            except PageChanged:
                print('Mic off, checking for Rax reload', flush=True)
                state = game.reconnect()
    finally:
        with suppress(PageChanged, websocket.WebSocketException, OSError):
            if game.ref:
                game.step(end=True)
        game.socket.close()


if __name__ == '__main__':
    main()
