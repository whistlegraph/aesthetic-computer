#!/usr/bin/env python3
"""check.py DIR — every note in songs/*.song against the saved noobnotes pages.

DIR holds <source>.html for each song. Notes only: the words are split into
syllables here, so they are compared by eye. Prints one line per song."""
import glob, html, os, re, sys
NOTE = re.compile(r'[\^.]?[A-G](?:#|b(?![a-z]))?')
def source_notes(path):
    s = open(path, encoding='utf-8', errors='replace').read()
    i = s.find('<div class="post-content">'); b = s[i:s.find('</div>', i)]
    b = html.unescape(re.sub(r'<[^>]+>', '', re.sub(r'<br\s*/?>|</p>', '\n', b))).replace('\xa0', ' ')
    out = []
    for line in b.replace('(D^)', '^D').split('\n'):
        t = re.sub(r'[\s\-]', '', line)
        if t and NOTE.sub('', t) == '': out.append(NOTE.findall(t))
    return out
here = os.path.dirname(os.path.abspath(__file__)); bad = 0
for f in sorted(glob.glob(os.path.join(here, 'songs', '*.song'))):
    head, body = open(f).read().split('\n---\n', 1)
    src = re.search(r'^source:\s*(\S+)', head, re.M).group(1)
    lines = [[n for t in l.split() for n in t.split('/')[0].split('-')] for l in body.split('\n') if '/' in l]
    order = re.search(r'^sings:\s*(.+)', head, re.M)  # line numbers in singing order, when a refrain is written once
    if order:
        spans = [list(map(int, r.split('-'))) for r in order.group(1).split()]
        lines = [lines[i - 1] for r in spans for i in range(r[0], r[-1] + 1)]
    mine = [n for l in lines for n in l]
    want = [n for l in source_notes(os.path.join(sys.argv[1], src + '.html')) for n in l]
    ok = mine == want
    note = ''
    if not ok:
        k = next((i for i, (a, b) in enumerate(zip(mine, want)) if a != b), min(len(mine), len(want)))
        note = f' first difference at note {k+1}: here {mine[k:k+6]} source {want[k:k+6]}'
    bad += not ok
    print(f"{'same' if ok else 'DIFF'}  {os.path.basename(f)}  {len(mine)} of {len(want)}{note}")
sys.exit(bool(bad))
