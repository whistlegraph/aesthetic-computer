"""Short positional cues, mixed by OpenAL on the local audio device."""
import ctypes as c
import ctypes.util
import math
import sys
from array import array

RATE = 22050
# (start, duration, frequency, gain). Pointer tones follow the prompt curtain.
NOTES = {
    "hover": [(0, .025, 1000, .09)],
    "click": [(0, .023, 600, .14), (.022, .035, 800, .12)],
    "key": [(0, .035, 530, .085), (0, .009, 1530, .045)],
    "erase": [(0, .03, 380, .08), (0, .008, 900, .04)],
    "think": [(0, .095, 330, .09), (.09, .12, 392, .075)],
    "done": [(0, .09, 523, .11), (.085, .15, 784, .095)],
}


def waveform(cue, pitch):
    notes = NOTES[cue]
    samples = array("h", [0]) * math.ceil(max(t + d for t, d, _, _ in notes) * RATE)
    for start, duration, hz, gain in notes:
        hz *= 2 ** (pitch / 12)
        length = int(duration * RATE)
        for i in range(length):
            amp = min(1, i / 45) * (1 - i / length) ** 2
            samples[int(start * RATE) + i] += round(32767 * gain * amp * math.sin(2 * math.pi * hz * i / RATE))
    return samples


def serve_windows():
    """winmm waveOut: Windows ships no OpenAL, so mix stereo cues through the system mixer."""
    winmm = c.WinDLL("winmm")

    class Format(c.Structure):
        _fields_ = [("tag", c.c_ushort), ("channels", c.c_ushort), ("rate", c.c_uint), ("bytes", c.c_uint),
                    ("align", c.c_ushort), ("bits", c.c_ushort), ("extra", c.c_ushort)]

    class Header(c.Structure):
        _fields_ = [("data", c.c_void_p), ("length", c.c_uint), ("recorded", c.c_uint), ("user", c.c_void_p),
                    ("flags", c.c_uint), ("loops", c.c_uint), ("next", c.c_void_p), ("reserved", c.c_void_p)]

    fmt = Format(1, 2, RATE, RATE * 4, 4, 16, 0)
    handle = c.c_void_p()
    if winmm.waveOutOpen(c.byref(handle), 0xFFFFFFFF, c.byref(fmt), 0, 0, 0):
        return
    size = c.sizeof(Header)
    heads = [Header() for _ in range(8)]
    keep = [None] * len(heads)
    buffers = {}
    count = 0
    for line in sys.stdin:
        cue, pitch, pan = line.split()
        x = max(-1, min(1, float(pan)))
        key = (cue, int(pitch), round(x, 1))
        if key not in buffers:
            mono = waveform(cue, int(pitch))
            angle = (key[2] + 1) * math.pi / 4
            left, right = math.cos(angle), math.sin(angle)
            stereo = array("h")
            for v in mono:
                stereo.append(round(v * left))
                stereo.append(round(v * right))
            buffers[key] = stereo
        for _ in range(len(heads)):
            slot = count % len(heads)
            count += 1
            head = heads[slot]
            if head.flags & 0x10:
                continue  # still playing
            if head.flags & 0x2:
                winmm.waveOutUnprepareHeader(handle, c.byref(head), size)
            data = buffers[key]
            keep[slot] = data
            head.data = data.buffer_info()[0]
            head.length = len(data) * 2
            head.flags = 0
            winmm.waveOutPrepareHeader(handle, c.byref(head), size)
            winmm.waveOutWrite(handle, c.byref(head), size)
            break
    winmm.waveOutReset(handle)
    winmm.waveOutClose(handle)


def serve():
    if sys.platform == "win32":
        return serve_windows()
    lib = c.CDLL(ctypes.util.find_library("OpenAL") or ctypes.util.find_library("openal") or "OpenAL32.dll")

    def bind(name, result, *args):
        fn = getattr(lib, name)
        fn.restype, fn.argtypes = result, args
        return fn

    ptr, uint, integer, real = c.c_void_p, c.c_uint, c.c_int, c.c_float
    open_device = bind("alcOpenDevice", ptr, c.c_char_p)
    create = bind("alcCreateContext", ptr, ptr, ptr)
    activate = bind("alcMakeContextCurrent", c.c_char, ptr)
    device = open_device(None)
    if not device:
        return
    context = create(device, None)
    if not context or activate(context) == b"\0":
        return
    sources = (uint * 8)()
    bind("alGenSources", None, integer, c.POINTER(uint))(len(sources), sources)
    buffer_new = bind("alGenBuffers", None, integer, c.POINTER(uint))
    buffer_data = bind("alBufferData", None, uint, integer, ptr, integer, integer)
    prop = bind("alSourcei", None, uint, integer, integer)
    position = bind("alSource3f", None, uint, integer, real, real, real)
    stop = bind("alSourceStop", None, uint)
    play = bind("alSourcePlay", None, uint)
    buffers = {}
    for count, line in enumerate(sys.stdin):
        cue, pitch, pan = line.split()
        key = (cue, int(pitch))
        if key not in buffers:
            samples = waveform(*key)
            buf = uint()
            buffer_new(1, c.byref(buf))
            buffer_data(buf, 0x1101, samples.buffer_info()[0], len(samples) * 2, RATE)  # AL_FORMAT_MONO16
            buffers[key] = buf.value
        source = sources[count % len(sources)]
        stop(source)
        prop(source, 0x1009, buffers[key])  # AL_BUFFER
        x = float(pan)
        position(source, 0x1004, x, 0, -math.sqrt(max(0, 1 - x*x)))  # AL_POSITION
        play(source)
    activate(None)
    bind("alcDestroyContext", None, ptr)(context)
    bind("alcCloseDevice", c.c_char, ptr)(device)


if __name__ == "__main__":
    serve()
