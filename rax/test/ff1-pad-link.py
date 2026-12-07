import importlib.util
from pathlib import Path
import unittest
from unittest.mock import patch

script = Path(__file__).resolve().parents[1] / "bin" / "ff1-pad-link.py"
spec = importlib.util.spec_from_file_location("pad_link", script)
pad = importlib.util.module_from_spec(spec)
spec.loader.exec_module(pad)


class ReconnectTest(unittest.TestCase):
    def test_sleeping_controller_keeps_its_bond_for_the_next_scan(self):
        with patch.object(pad, "info", return_value="Paired: yes\nTrusted: yes"), \
             patch.object(pad, "ctl", side_effect=["Failed to connect", "Connection successful"]) as ctl:
            self.assertFalse(pad.link("pad", "Xbox"))
            self.assertTrue(pad.link("pad", "Xbox"))
            self.assertEqual([c.args for c in ctl.call_args_list], [("connect", "pad")] * 2)

    def test_connected_controller_opens_rax_once(self):
        connected = [("pad", "Xbox Wireless Controller")]
        with patch.object(pad, "ctl"), patch.object(pad, "monitor"), \
             patch.object(pad, "devices", side_effect=[connected, connected, StopIteration]), \
             patch.object(pad.time, "sleep"), patch.object(pad.subprocess, "run") as start:
            with self.assertRaises(StopIteration):
                pad.main()
            start.assert_called_once_with(
                ["systemctl", "--user", "--no-block", "start", "rax-game.service"], check=False)


if __name__ == "__main__":
    unittest.main()
