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


def serve():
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
