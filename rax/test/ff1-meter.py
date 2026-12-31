"""Run with python3 -B rax/test/ff1-meter.py. No hardware or speech model."""
from array import array
from contextlib import redirect_stderr
from io import StringIO
from pathlib import Path
import importlib.util
import sys
import unittest
from unittest.mock import Mock, patch

path = Path(__file__).resolve().parents[1] / 'bin' / 'ff1-voice.py'
spec = importlib.util.spec_from_file_location('ff1_voice', path)
voice = importlib.util.module_from_spec(spec)
with patch.dict(sys.modules, websocket=Mock()):
    spec.loader.exec_module(voice)


def frame(value):
    return array('h', [value] * (voice.FRAME // 2)).tobytes()


class MeterTest(unittest.TestCase):
    def test_peak_is_bounded_and_resets(self):
        meter = voice.Meter()
        for value, step in [(0, 0), (32, 2), (100, 5), (-32768, 8), (0, 8)]:
            self.assertIsNone(meter.feed(frame(value)))
            self.assertEqual(meter.peak, step)
        meter.reset()
        self.assertEqual(meter.peak, 0)

    def test_blackshark_only(self):
        source = 'alsa_input.usb-BlackShark.mono'
        others = '7 alsa_output.usb-BlackShark.monitor\n8 alsa_input.usb-other.mono'
        with patch.object(voice.subprocess, 'check_output', return_value=others) as probe:
            with self.assertRaises(ValueError):
                voice.device('sources')
            probe.return_value += '\n9 ' + source
            self.assertEqual(voice.device('sources'), source)
            probe.return_value += '\n10 ' + source
            with self.assertRaises(ValueError):
                voice.device('sources')

    def test_meter_sends_levels_without_sidetone_or_text(self):
        game = Mock()
        game.step.return_value = {'enabled': False}
        data = frame(100)
        with (patch.object(voice, 'device', return_value='headset') as device,
              patch.object(voice.subprocess, 'Popen') as launch,
              patch.object(voice.subprocess, 'check_output') as loopback,
              patch.object(voice.select, 'select', return_value=([1], [], [])),
              patch.object(voice.os, 'read', side_effect=[data[:19], data[19:]])):
            self.assertEqual(voice.listen(game, voice.Meter(), False), {'enabled': False})
            game.step.assert_called_once_with(level=5)
            device.assert_called_once_with('sources')
            self.assertIn('--device=headset', launch.call_args.args[0])
            loopback.assert_not_called()
            launch.return_value.__enter__.return_value.terminate.assert_called_once()

    def test_wait_never_starts_listening_after_sign_in(self):
        entered = []
        def attach(game, start):
            entered.append(start)
            game.ref = None if len(entered) == 1 else 'receiver'
        with (patch.object(voice.Game, 'attach', attach),
              patch.object(voice.urllib.request, 'urlopen') as pages,
              patch.object(voice.time, 'sleep'),
              patch.object(voice.subprocess, 'Popen') as mic):
            pages.return_value.__enter__.return_value.read.return_value = (
                b'[{"type":"page","url":"https://rax.ac/","id":"current"}]')
            game = voice.Game(1000, False, False, wait=True)
            self.assertEqual(entered, [False, False])
            self.assertEqual(game.ref, 'receiver')
            mic.assert_not_called()

    def test_incompatible_switches_fail_before_connecting(self):
        for args in (['--meter', '--check'], ['--meter', '--fixture', 'dummy.wav'],
                     ['--wait'], ['--wait', '--meter', '--start']):
            with (patch.object(sys, 'argv', ['ff1-voice', '1000', *args]),
                  patch.object(voice, 'Game') as game, redirect_stderr(StringIO()),
                  self.assertRaises(SystemExit) as exc):
                voice.main()
            self.assertEqual(exc.exception.code, 2)
            game.assert_not_called()


if __name__ == '__main__':
    unittest.main()
