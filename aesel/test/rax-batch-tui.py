"""Queued Rax tickets leave the real TUI as one turn, on a fresh thread once the old one is large."""
import errno, fcntl, json, os, pty, select, shutil, struct, subprocess, tempfile, termios, time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
STAMP = '[inbox from rax:@jeffrey · 2026-12-13 16:06] '
OLD = ('\nWork only on this Rax request. For a code change, test the affected behavior, commit only that change, '
       'deploy with ac-deploy rax --push and verify production. Report the ticket number and outcome. '
       'Keep normal approval checks. If unclear, ask before deploying.')

with tempfile.TemporaryDirectory(prefix='aesel-rax-batch-') as tmp:
    root = Path(tmp).resolve()
    (root / 'piece.mjs').write_text('export function paint({wipe}) { wipe(0); }\n')
    checkpoint = root / 'session.json'
    queued = [
        'warm up first',
        {'inbox': True, 'from': 'rax:@jeffrey', 'text': STAMP + 'Rax ticket e49135. even decals' + OLD,
         'ticketId': 'rax-e49135fd16643c7c'},
        {'inbox': True, 'from': 'rax:@jeffrey', 'text': STAMP + 'Rax ticket 037b52. read my last chats',
         'ticketId': 'rax-037b52a06206492d'},
    ]
    checkpoint.write_text(json.dumps({
        'schema': 1, 'cwd': str(root), 'backend': 'codex', 'model': 'fixture-model',
        'live': {'file': str(root / 'piece.mjs'), 'runtime': 'mjs', 'channel': 'fixture-channel'},
        'ui': {'entries': [{'id': 'old', 'kind': 'user', 'text': 'saved conversation'}],
               'input': '', 'cursor': 0, 'history': [], 'queued': queued, 'medium': 'piece'},
        'options': {'autopublish': False, 'mouseEnabled': False},
        'engine': {'threadId': 'fixture'}, 'handoff': '', 'archivedConversation': [],
    }))
    log = root / 'events.jsonl'
    env = {k: v for k, v in os.environ.items() if not k.startswith(('AESEL_', 'SLAB_')) and k not in ('HOME', 'NODE_OPTIONS')}
    env.update(TERM='xterm-256color', NO_COLOR='1', SLAB_HOME=str(root / 'slab'), AESEL_TEST_LOG=str(log),
               AESEL_HISTORY_DIR=str(root / 'history'), AESEL_TRANSCRIPTS=str(root / 'transcripts'),
               AESEL_CONFIG_DIR=str(root / '.config/aesel'))
    master, slave = pty.openpty()
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 30, 110, 0, 0))
    child = subprocess.Popen([shutil.which('node'), '--import', str(ROOT / 'test/harness-tui-fixture.mjs'),
                              '--import', str(ROOT / 'test/rax-batch-fixture.mjs'), str(ROOT / 'src/tui.mjs'),
                              '--cwd', str(root), '--continue-session', '--checkpoint', str(checkpoint),
                              '--private', '--no-autopublish', '--pro'],
                             stdin=slave, stdout=slave, stderr=slave, env=env)
    os.close(slave)
    output = bytearray()

    def events():
        return [json.loads(line) for line in log.read_text().splitlines()] if log.exists() else []

    def wait_for(predicate, seconds=15):
        until = time.monotonic() + seconds
        while time.monotonic() < until:
            if select.select([master], [], [], .05)[0]:
                try: output.extend(os.read(master, 65536))
                except OSError as error:
                    if error.errno != errno.EIO: raise
                    # Linux can close the PTY just before poll sees the exit.
                    child.wait(timeout=max(0, until - time.monotonic()))
                    break
            if predicate(): return
        assert predicate(), output.decode(errors='replace')[-5000:] + '\n' + json.dumps(events(), indent=1)[-3000:]

    try:
        turns = lambda: [e['text'] for e in events() if e['event'] == 'turn']
        wait_for(lambda: len(turns()) >= 2)
        first, second = turns()[:2]
        assert first.startswith('warm up first'), first
        assert second.startswith('2 Rax tickets arrived together'), second
        assert 'e49135. even decals' in second and '037b52. read my last chats' in second, second
        assert 'group tickets by intended outcome' in second and 'each task with its ticket numbers' in second, second
        assert 'Work only on this Rax request' not in second, second
        connects = [e for e in events() if e['event'] == 'connected']
        assert len(connects) == 2, f'expected a fresh thread before the tickets, saw {len(connects)} connects'
        wait_for(lambda: b'fresh thread' in output and b'2 tickets in one turn' in output)
        os.write(master, b'\x15/quit\r')
        wait_for(lambda: child.poll() is not None, 30)
        assert child.returncode == 0
        restored = json.loads(checkpoint.read_text())
        assert restored['ui']['queued'] == [], restored['ui']['queued']
        assert list((root / '.aesel' / 'threads').glob('*.json')), 'the long thread was not archived'
        print('rax batch tui: ok')
    finally:
        if child.poll() is None: child.kill()
