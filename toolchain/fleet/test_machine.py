"""Offline checks for ac-machine. No SSH connections."""
import contextlib
import hashlib
import io
from pathlib import Path
import runpy
import tempfile
import unittest
from unittest.mock import patch

import machine


headroom = runpy.run_path(str(machine.HERE / "machine-worker.py"))["headroom"]


def healthy(host, kind):
    return dict(host=host, reasons=[], cores=8, load=1, memory=50, disk=80)


class TestChooser(unittest.TestCase):
    def test_priorities(self):
        for kind, order in (("browser", ["poorslice", "panda", "chicken"]),
                            ("keeps", ["poorslice", "panda", "chicken"]),
                            ("swift", ["poorslice", "chicken", "panda"])):
            reports = [healthy(host, kind) for host in reversed(order)]
            self.assertEqual([m["host"] for m in machine.rank(reports, kind)], order)

    def test_load_can_outweigh_preference(self):
        preferred = healthy("poorslice", "browser")
        preferred["load"] = 8
        other = healthy("panda", "browser")
        self.assertEqual(machine.rank([preferred, other], "browser")[0]["host"], "panda")

    def test_resource_limits(self):
        self.assertEqual(list(headroom(8, 12, 15, 20)), [])
        self.assertEqual(len(list(headroom(8, 12.1, 14, 19.99))), 3)

    @patch("machine.socket.gethostname", return_value="Poorslice.local")
    @patch("machine.probe", side_effect=healthy)
    def test_skip_self_and_pin(self, probe, hostname):
        self.assertEqual(machine.choose("browser", "poorslice"), (None, []))
        probe.assert_not_called()
        self.assertEqual(machine.choose("browser", "chicken")[0], "chicken")
        probe.assert_called_once_with("chicken", "browser")

    @patch("machine.socket.gethostname", return_value="neo")
    @patch("machine.probe")
    def test_defer_even_when_pinned(self, probe, hostname):
        reasons = dict(poorslice="busy", chicken="guard deferred", panda="unreachable")
        probe.side_effect = lambda h, k: dict(host=h, reasons=[reasons[h]])
        with patch("sys.argv", ["ac-machine", "keeps"]), patch("machine.remote") as run:
            with contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(machine.main(), 75)
            run.assert_not_called()
        self.assertIsNone(machine.choose("keeps", "chicken")[0])

    def test_artifact_integrity_and_no_overwrite(self):
        data = b"binary"
        wire = hashlib.sha256(data).hexdigest().encode() + b"\n" + data
        with tempfile.TemporaryDirectory() as folder, contextlib.redirect_stdout(io.StringIO()):
            path = Path(folder) / "product"
            with self.assertRaisesRegex(ValueError, "hash mismatch"):
                machine.receive(wire + b"?", path, "swift", None)
            with self.assertRaisesRegex(ValueError, "invalid screenshot"):
                machine.receive(wire, path, "browser", None)
            self.assertFalse(path.exists())
            machine.receive(wire, path, "swift", None)
            self.assertEqual(path.read_bytes(), data)
            self.assertTrue(path.stat().st_mode & 0o100)
            with self.assertRaises(FileExistsError):
                machine.receive(wire, path, "swift", None)


if __name__ == "__main__":
    unittest.main()
