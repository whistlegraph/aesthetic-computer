"""One offline provider turn through the TUI, local transcript, and metrics CLI."""
import json
import os
from pathlib import Path
import pty
import select
import shutil
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
node = shutil.which("node")
with tempfile.TemporaryDirectory(prefix="aesel-metrics-") as tmp:
    root = Path(tmp)
    env = dict(os.environ, HOME=tmp, PATH="/usr/bin:/bin", TERM="xterm-256color", AESEL_TEST_LOG=str(root / "events"),
               SLAB_HOME=str(root / "slab"), AESEL_CONFIG_DIR=str(root / ".config/aesel"),
               AESEL_HISTORY_DIR=str(root / "history"), AESEL_TRANSCRIPTS=str(root / "transcripts"))
    for key in ("AESEL_DESKTOP", "AESEL_DESKTOP_SESSION", "AESEL_SESSION_ID"):
        env.pop(key, None)
    cli = [node, str(ROOT / "src/terminal-cli.mjs"), "metrics"]
    subprocess.run(cli + ["--enable"], check=True, env=env, capture_output=True)
    (root / "finish").touch()
    master, slave = pty.openpty()
    child = subprocess.Popen([node, "--import", str(ROOT / "test/activity-tui-fixture.mjs"),
                              str(ROOT / "src/tui.mjs"), "--cwd", tmp, "--pro", "--backend", "codex",
                              "--prompt", "Fixture turn", "--no-autopublish"],
                             stdin=slave, stdout=slave, stderr=slave, env=env)
    os.close(slave)
    try:
        deadline = time.monotonic() + 15
        while time.monotonic() < deadline:
            if select.select([master], [], [], .05)[0]:
                os.read(master, 65536)
            files = (root / "transcripts").glob("*/events.jsonl")
            if any('"kind":"turn","status":"completed"' in f.read_text() for f in files):
                break
        else:
            raise AssertionError("TUI did not finish the fixture turn")
        report = json.loads(subprocess.check_output(cli + ["--json"], env=env))
        assert report["byEngine"]["codex"]["tokens"] == 6400
        assert report["totals"]["turnsWithUSD"] == 0
        shell = next(t for t in report["byTool"] if t["tool"] == "shell")
        assert shell["calls"] == shell["knownOutcomes"] == 12
        assert "RAW_" not in json.dumps(report)
        print("PASS: a real TUI turn reports 6400 tokens, unknown price, and 12 completed shell calls")
    finally:
        if child.poll() is None:
            os.write(master, b"/quit\r")
        try:
            child.wait(timeout=3)
        except subprocess.TimeoutExpired:
            child.kill()
            child.wait()
        os.close(master)
