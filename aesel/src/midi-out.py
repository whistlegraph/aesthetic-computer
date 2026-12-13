"""General MIDI out for the typing voice and concert mode.

Reads one command per line on stdin:  on CH NOTE VEL · off CH NOTE · prog CH N · quiet
Windows only: winmm drives the Microsoft GS Wavetable Synth (or a device named in
AESEL_MIDI_DEVICE, by index or by part of its name). That synth is over 200 ms
late, so midi-synth.cs and midi-out.ps1 serve first; this is the fallback and the
named-device path.
Prints `ready` once the device is open."""
import ctypes as c
import os
import sys


class Caps(c.Structure):
    _fields_ = [("mid", c.c_ushort), ("pid", c.c_ushort), ("version", c.c_uint), ("name", c.c_wchar * 32),
                ("technology", c.c_ushort), ("voices", c.c_ushort), ("notes", c.c_ushort), ("channels", c.c_ushort),
                ("support", c.c_uint)]


def pick(winmm):
    count = winmm.midiOutGetNumDevs()
    names = []
    for i in range(count):
        caps = Caps()
        winmm.midiOutGetDevCapsW(c.c_size_t(i), c.byref(caps), c.sizeof(caps))
        names.append(caps.name)
    want = os.environ.get("AESEL_MIDI_DEVICE", "").strip()
    if want.isdigit() and int(want) < count:
        return int(want)
    if want:
        for i, name in enumerate(names):
            if want.lower() in name.lower():
                return i
    for i, name in enumerate(names):
        if "wavetable" in name.lower():
            return i
    return 0xFFFFFFFF  # the MIDI mapper


def serve():
    if sys.platform != "win32":
        return
    winmm = c.WinDLL("winmm")
    handle = c.c_void_p()
    if winmm.midiOutOpen(c.byref(handle), c.c_uint(pick(winmm)), 0, 0, 0):
        return
    print("ready", flush=True)

    def send(status, a=0, b=0):
        winmm.midiOutShortMsg(handle, status | (a << 8) | (b << 16))

    for line in sys.stdin:
        parts = line.split()
        if not parts:
            continue
        try:
            cmd, args = parts[0], [int(x) for x in parts[1:]]
            if cmd == "on":
                send(0x90 | args[0] & 15, args[1] & 127, args[2] & 127)
            elif cmd == "off":
                send(0x80 | args[0] & 15, args[1] & 127, 0)
            elif cmd == "prog":
                send(0xC0 | args[0] & 15, args[1] & 127)
            elif cmd == "quiet":
                for ch in range(16):
                    send(0xB0 | ch, 123, 0)  # all notes off
        except (ValueError, IndexError):
            continue
    for ch in range(16):
        send(0xB0 | ch, 123, 0)
    winmm.midiOutReset(handle)
    winmm.midiOutClose(handle)


if __name__ == "__main__":
    serve()
