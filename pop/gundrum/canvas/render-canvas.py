"""Render the Gundrumbasic portrait loop to an intermediate MJPEG AVI."""
import argparse
from pathlib import Path

import cv2
import numpy as np

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("output", type=Path)
args = parser.parse_args()
cv2.setNumThreads(1)

cover = Path(__file__).resolve().parents[1] / "cover/gundrumbasic-cover-3000.jpg"
portrait = cv2.imread(str(cover))
width, height, fps = 594, 1056, 24
frames = round(16 * 60 / 172 * fps)
rows, cols = np.indices((height, width), dtype=np.float32)
scanline = rows[:, :1]
rng = np.random.default_rng(172)
grain_fields = rng.normal(0, 1, (2, height, width)).astype(np.float32)
grain_fields = np.stack([cv2.GaussianBlur(field, (3, 1), .85) for field in grain_fields])
tone = np.arange(256, dtype=np.float32) / 255
midtone = np.sin(np.pi * tone)
# Offsets in BGR. The paper white and the deepest ink retain their density.
cool = np.array([24, 5, -14])
warm = np.array([-13, 4, 16])
movie = cv2.VideoWriter(str(args.output), cv2.VideoWriter_fourcc(*"MJPG"),
                        fps, (width, height))
if not movie.isOpened():
    raise OSError(f"Cannot open {args.output}")
try:
    # Supersample the still before projecting the moving phone crop.
    portrait = cv2.resize(portrait, (1280, 1280), interpolation=cv2.INTER_AREA)
    source_size = portrait.shape[0]
    for frame in range(frames):
        phase = 2 * np.pi * frame / frames
        warm_mix = (1 - np.cos(phase)) / 2
        # Stone Club's breathing crop, one small closed cycle over four bars.
        zoom = 1.055 + .024 * warm_mix
        scale = float(source_size / (height * zoom))
        x = source_size * .50 + (cols - (width - 1) / 2) * scale
        y = source_size * .49 + (rows - (height - 1) / 2) * scale
        # Two short tracking slips per loop. Nearby rows drag together.
        slip = (.5 + .5 * np.cos(2 * phase - 2.4)) ** 10
        band_y = height * (.53 + .24 * np.sin(phase))
        band = np.exp(-.5 * ((scanline - band_y) / 32) ** 2)
        drag = np.sin(scanline * .16 + 5 * phase) + .42 * np.sin(scanline * .55 - phase)
        x += (8.5 * scale * slip * band * drag).astype(np.float32)
        crop = cv2.remap(portrait, x, y, cv2.INTER_LINEAR)
        tint = (1 - warm_mix) * cool + warm_mix * warm
        lut = np.clip(255 * tone[:, None] + midtone[:, None] * tint, 0, 255)
        gray = cv2.cvtColor(crop, cv2.COLOR_BGR2GRAY)
        colored = lut[gray].astype(np.uint8)
        # Return a little original lipstick through the full-frame color wash.
        silver = cv2.addWeighted(colored, .76, crop, .24, 0)
        grain = grain_fields[0] * np.cos(9 * phase) + grain_fields[1] * np.sin(9 * phase)
        grain *= 4.5 + 5 * slip * band
        movie.write(np.clip(silver + grain[:, :, None], 0, 255).astype(np.uint8))
finally:
    movie.release()
