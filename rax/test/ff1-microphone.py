"""Verify the boundary before the bridge opens PulseAudio or starts captioning."""
import importlib.util
import pathlib
import unittest
from unittest.mock import MagicMock, patch

path = pathlib.Path(__file__).resolve().parents[1] / 'bin' / 'ff1-volume.py'
spec = importlib.util.spec_from_file_location('rax_ff1_volume', path)
bridge = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bridge)


class MicrophoneTest(unittest.TestCase):
    def handler(self, authorization):
        handler = object.__new__(bridge.Handler)
        handler.headers = {'Origin': 'https://rax.ac', 'Authorization': authorization}
        handler.send_error = MagicMock()
        return handler

    def test_refuses_before_physical_capture(self):
        with patch.dict(bridge.os.environ, RAX_FF1_HEADSET_MIC='1'), patch.object(bridge, 'pulse') as pulse:
            for header in ('', 'Bearer jeffrey', 'Bearer ' + 'a' * 36):
                handler = self.handler(header)
                with patch.object(bridge.mic_verifier, 'open', side_effect=OSError('offline')):
                    handler.stream_microphone()
                handler.send_error.assert_called_once_with(403)
            pulse.assert_not_called()

    def test_binds_authorization_to_fixed_server_path(self):
        grant = 'a' * 36
        handler = self.handler('Bearer ' + grant)
        with patch.object(bridge.mic_verifier, 'open') as verify:
            verify.return_value.__enter__.return_value.status = 204
            self.assertTrue(handler.microphone_allowed())
            request = verify.call_args.args[0]
            self.assertEqual(request.full_url, 'https://rax.ac/microphone-access')
            self.assertEqual(request.get_header('Authorization'), 'Bearer ' + grant)


if __name__ == '__main__':
    unittest.main()
