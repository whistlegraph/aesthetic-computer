import hashlib
import io
import json
import os
from pathlib import Path
import runpy
import tempfile
import unittest
from unittest.mock import patch

drop = runpy.run_path(str(Path(__file__).with_name("ac-drop")))


class Delivery(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.desktop = Path(tmp.name) / "Desktop"
        self.desktop.mkdir()
        env = patch.dict(os.environ, HOME=tmp.name)
        env.start()
        self.addCleanup(env.stop)

    def deliver(self, name, data=b"hello", expected=b"hello"):
        header = dict(name=name, size=len(expected), sha256=hashlib.sha256(expected).hexdigest())
        return drop["receive"](io.BytesIO(json.dumps(header).encode() + b"\n" + data))

    def test_duplicate(self):
        name = "a file '1'.mp4"
        (self.desktop / name).write_bytes(b"original")
        receipt = self.deliver(name)
        self.assertEqual((self.desktop / name).read_bytes(), b"original")
        self.assertEqual(Path(receipt["path"]), self.desktop / "a file '1' (2).mp4")
        self.assertEqual(Path(receipt["path"]).read_bytes(), b"hello")

    def test_invalid(self):
        for name in ("../x", "/tmp/example", "a/b", ".hidden", "a\nb"):
            with self.assertRaises(ValueError):
                self.deliver(name)
        for body in (b"hell", b"wrong", b"hello!"):
            with self.assertRaises(ValueError):
                self.deliver("file", body)
        self.assertEqual(list(self.desktop.iterdir()), [])


if __name__ == "__main__":
    unittest.main()
