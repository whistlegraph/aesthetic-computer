"""Split raw 44.1 kHz stereo float audio into drums / bass / other / vocals (htdemucs).
Runs in the demucs venv. Writes <out>/<stem>.f32 beside nothing else.

  open-stems.py <in.f32> <outdir>
"""
import sys, numpy as np, torch
from demucs.pretrained import get_model
from demucs.apply import apply_model
x = np.fromfile(sys.argv[1], np.float32).reshape(-1, 2).T.copy()
model = get_model('htdemucs'); model.eval()
wav = torch.from_numpy(x); ref = wav.mean(0); m, s = ref.mean(), ref.std()
with torch.no_grad():
    y = apply_model(model, ((wav - m) / s)[None], device='cpu', shifts=1, split=True, overlap=0.25, progress=False)[0] * s + m
for name, st in zip(model.sources, y):
    st.numpy().T.astype(np.float32).tofile(f'{sys.argv[2]}/{name}.f32')
print('open-stems:', ', '.join(model.sources))
