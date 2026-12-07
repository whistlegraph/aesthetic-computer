"""imab Spotify Canvas: the butterfly drawn stroke by stroke on a sheet of paper, with each cell's word under it.

The paper plate is gens/plate.png (an illy render of a blank sheet on the cover's fabric). The ink is the real
ink of the cover's 20 drawings (cover/gens/remaster-gptimage.png), registered cell to cell so the drawing
builds in place. Each cell's new stroke draws on in hot pink along its own length, then goes black when the
next stroke starts. The finished butterfly holds, the ink fades off the paper, and the loop restarts on blank
paper, so the last frame runs straight into the first.
usage: draw-canvas.py FRAMES_DIR        (then encode FRAMES_DIR/f%04d.png at 30 fps)
"""
import sys, os, numpy as np
from PIL import Image
from scipy import ndimage as nd
G = '/Users/jas/aesthetic-computer/pop/imab/cover/'
C = '/Users/jas/aesthetic-computer/pop/imab/canvas/'
FRAMES = sys.argv[1]; os.makedirs(FRAMES, exist_ok=True)

# the cover's cell finder and new-stroke masks: everything in new-stroke.py before its debug/render tail
code = open(G + 'bin/new-stroke.py').read().split('\nimport os\nif os.environ')[0]
sys.argv = ['x', G + 'gens/remaster-gptimage.png', '/dev/null/unused']
exec(code)   # gives im, ink, masks [(mk,y,x)], new [padded], register, PAD, u
assert len(masks) == 20 and len(new) == 20

FW, FH, FPS = 720, 1280, 30
HOT = np.array([1.0, 0.0, 0.62], np.float32)

# ---- chain registration: frame = fit*(A_i*q + B_i) + off, q in cell-i padded coords (y, x)
A = [np.array([1., 1.])]; B = [np.array([0., 0.])]
for i in range(1, 20):
    cur = np.pad(masks[i][0], PAD); prev = np.pad(masks[i - 1][0], PAD)
    _, sy, sx, dy, dx = register(prev, cur); s = np.array([sy, sx]); d = np.array([dy, dx], float)
    A.append(A[-1] / s); B.append(B[-1] - A[-1] * d)
lo = np.array([1e9, 1e9]); hi = -lo
for (mk, y, x), a, b in zip(masks, A, B):
    h, w = mk.shape; lo = np.minimum(lo, a * PAD + b); hi = np.maximum(hi, a * (np.array([h, w]) + PAD) + b)

# ---- paper plate and where the sheet sits on it
plate = np.asarray(Image.open(C + 'gens/plate.png').convert('RGB').resize((FW, FH), Image.LANCZOS)).astype(np.float32) / 255
sheet = (plate.min(-1) > 0.80) & (plate.max(-1) - plate.min(-1) < 0.06)
sheet = nd.binary_opening(sheet, iterations=3); lab, _ = nd.label(sheet)
big = np.argmax(np.bincount(lab.ravel())[1:]) + 1; ys, xs = np.where(lab == big)
PY0, PY1, PX0, PX1 = ys.min(), ys.max(), xs.min(), xs.max()
print('sheet', PX0, PY0, PX1, PY1)
pcx = (PX0 + PX1) / 2; pw, ph = PX1 - PX0, PY1 - PY0
# drawing box: upper part of the sheet; the word goes underneath
DBOX = (0.74 * pw, 0.60 * ph); dcy = PY0 + 0.40 * ph
fit = min(DBOX[0] / (hi[1] - lo[1]), DBOX[1] / (hi[0] - lo[0]))
off = np.array([dcy, pcx]) - fit * (lo + hi) / 2
WORD_TOP = PY0 + 0.75 * ph; WORD_SCALE = min(fit, 1.35)
print('fit %.2f word scale %.2f' % (fit, WORD_SCALE))

Lum = im @ np.array([.299, .587, .114], np.float32)
dark = np.clip((0.93 - Lum) / (0.93 - 0.12), 0, 1); dark[dark < 0.12] = 0

def warp(layer, a, b):
    """cell-padded layer -> frame"""
    m = 1 / (fit * a); o = -(off + fit * b) / (fit * a)
    return nd.affine_transform(layer, m, offset=o, output_shape=(FH, FW), order=1, cval=0)

def geodesic(nw, old):
    """0..1 along the new stroke, starting at the end that touches the old drawing"""
    if not nw.any(): return np.zeros(nw.shape, np.float32)
    ys_, xs_ = np.where(nw); y0, y1, x0, x1 = ys_.min(), ys_.max() + 1, xs_.min(), xs_.max() + 1
    sub = nw[y0:y1, x0:x1]; geo = np.full(sub.shape, -1.0, np.float32)
    if old.any():
        dist_old = nd.distance_transform_edt(~old)[y0:y1, x0:x1]
        start = sub & (dist_old <= dist_old[sub].min() + 1.5)
        sl_, sn_ = nd.label(start, structure=np.ones((3, 3)))
        if sn_ > 1:   # touches the drawing at both ends: one pen, so start at the top-left end
            cm = nd.center_of_mass(start, sl_, range(1, sn_ + 1)); start = sl_ == 1 + int(np.argmin([cy_ + cx_ for cy_, cx_ in cm]))
    else:   # the first C: start at its top end
        start = sub & (np.arange(sub.shape[0])[:, None] <= ys_.min() - y0 + 2)
    reached = start.copy(); geo[start] = 0; k = 0; st = np.ones((3, 3), bool)
    while True:
        nxt = nd.binary_dilation(reached, structure=st, mask=sub); fresh = nxt & ~reached
        if not fresh.any(): break
        k += 1; geo[fresh] = k; reached = nxt
    geo[sub & (geo < 0)] = k
    out = np.zeros(nw.shape, np.float32); out[y0:y1, x0:x1] = np.where(sub, geo / max(k, 1), 0); return out

# ---- words: ink under each drawing, not part of any drawing
drawn = np.zeros(ink.shape, bool)
for mk, y, x in masks: drawn[y:y + mk.shape[0], x:x + mk.shape[1]] |= mk
near_border = np.zeros(ink.shape, bool); mb = int(6 * u)
mi = int(22 * u)
near_border[top + mi:bot - mb, left + mi:right - mi] = True   # words run closer to the bottom rule than drawings: ROOM! sits on it; the sides keep the marker tip out
word_dark = (mx < 0.42) & ((mx - mn) < 0.18) & near_border
words_ink = word_dark & ~nd.binary_dilation(drawn, iterations=int(3 * u))
wl, wn = nd.label(nd.binary_dilation(words_ink, iterations=int(5 * u)) )
cols = [(y + mk.shape[0], x + mk.shape[1] / 2, x, x + mk.shape[1]) for mk, y, x in masks]  # bottom, centre x, left, right
word_of = [[] for _ in range(20)]
for j, sl in enumerate(nd.find_objects(wl)):
    comp = (wl[sl] == j + 1) & words_ink[sl]
    if comp.sum() < 12 * u * u: continue
    cy, cx = (sl[0].start + sl[0].stop) / 2, (sl[1].start + sl[1].stop) / 2
    hgt, wid = sl[0].stop - sl[0].start, sl[1].stop - sl[1].start
    above = [c for c in range(20) if -30 * u < cy - cols[c][0] < 150 * u]   # by the word's centre: a tall '!' starts above the drawing's foot
    if not above: continue
    iy, ix = np.where(comp); ih, iw = np.ptp(iy) + 1, np.ptp(ix) + 1        # the ink's own extent, not the dilated label's
    if iw > 3 * ih and ih < 14 * u:      # a dash: it belongs to the syllable on its left
        left = [c for c in above if cols[c][1] < cx]; c = max(left, key=lambda c: cols[c][1]) if left else min(above, key=lambda c: abs(cols[c][1] - cx))
    else:
        c = min(above, key=lambda c: abs(cols[c][1] - cx))
    word_of[c].append(sl)
def word_layer(c):
    sls = word_of[c]
    if not sls: return None
    y0 = min(s[0].start for s in sls); y1 = max(s[0].stop for s in sls); x0 = min(s[1].start for s in sls); x1 = max(s[1].stop for s in sls)
    m = 4; a_ = dark[y0 - m:y1 + m, x0 - m:x1 + m] * nd.binary_dilation(words_ink[y0 - m:y1 + m, x0 - m:x1 + m], iterations=2)
    hh, ww = a_.shape; s = WORD_SCALE
    ty, tx = WORD_TOP, pcx - ww * s / 2
    return nd.affine_transform(a_, [1 / s, 1 / s], offset=[-ty / s, -tx / s], output_shape=(FH, FW), order=1)
print('words per cell', [[(s_[0].start, s_[1].start, s_[0].stop - s_[0].start, s_[1].stop - s_[1].start) for s_ in w] for w in word_of])

# ---- per-cell layers in the frame
def cell_layers(i):
    mk, y, x = masks[i]; h, w = mk.shape
    reg = np.pad(np.zeros_like(mk, np.float32), PAD); reg[PAD:PAD + h, PAD:PAD + w] = dark[y:y + h, x:x + w]
    cur = np.pad(mk, PAD); nw = new[i] & cur
    area = nd.binary_dilation(cur, iterations=2)
    nwa = nd.binary_dilation(nw, iterations=2) & area
    old_a = reg * (area & ~nwa); new_a = reg * nwa
    geo = geodesic(nwa, cur & ~nwa)
    return dict(old=warp(old_a, A[i], B[i]), new=warp(new_a, A[i], B[i]), geo=warp(geo, A[i], B[i]), word=word_layer(i))

INK = np.array([0.10, 0.09, 0.11], np.float32)
def compose(L, reveal, pink=True, ink_fade=1.0, word_a=1.0):
    """multiply ink onto the paper: old ink black, the new stroke pink up to `reveal` along its length"""
    a_old = np.clip(L['old'] * 1.15, 0, 1) * ink_fade
    front = np.clip((reveal * 1.06 - L['geo']) / 0.06, 0, 1) if reveal < 1 else 1.0
    a_new = np.clip(L['new'] * 1.15, 0, 1) * front * ink_fade
    out = plate * (1 - a_old[..., None] * (1 - INK))
    col = HOT if pink else INK
    if pink: a_new = np.clip(a_new * 1.6, 0, 1) ** 0.6
    out = out * (1 - a_new[..., None] * (1 - col))
    if L['word'] is not None:
        aw = np.clip(L['word'] * 1.15, 0, 1) * word_a * ink_fade
        out = out * (1 - aw[..., None] * (1 - INK))
    return out

def save(n, img):
    Image.fromarray((np.clip(img, 0, 1) * 255 + .5).astype(np.uint8)).save(f'{FRAMES}/f{n:04d}.png')

# ---- timeline, 240 frames at 30 fps = 8.000 s
DRAW, HOLD = 6, 3              # per cell: 6 frames drawing the pink stroke, 3 holding it
FINAL, FADE, BLANK = 33, 24, 3
n = 0; last = None
for i in range(20):
    L = cell_layers(i)
    for k in range(DRAW + HOLD):
        rev = min(1.0, (k + 1) / DRAW)
        word_a = min(1.0, (k + 1) / 3)
        img = compose(L, rev, word_a=word_a)
        save(n, img); n += 1
    last = compose(L, 1.0, pink=True)
    print('cell', i + 1, 'frames', n)
for k in range(FINAL): save(n, last); n += 1
for k in range(FADE):
    f = 1 - (k + 1) / (FADE + 1); f = f * f * (3 - 2 * f)
    save(n, compose(L, 1.0, ink_fade=f)); n += 1
for k in range(BLANK): save(n, plate); n += 1
print('frames', n)
