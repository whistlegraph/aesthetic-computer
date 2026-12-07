import numpy as np, colorsys
from PIL import Image
from scipy import ndimage as nd
S='/private/tmp/claude-501/s/519704678517/scratchpad/'
im=np.asarray(Image.open(S+'cdn/score.png').convert('RGB')).astype(np.float32)/255
mx=im.max(-1); mn=im.min(-1); sat=(mx-mn)/np.maximum(mx,1e-6)
bg=np.median(im.reshape(-1,3),0); print('bg',bg, im.shape)
d=np.abs(im-bg).sum(-1)
grey=(d>0.25)&(np.abs(im[...,0]-im[...,2])<0.12)&(im.mean(-1)<0.72)   # the drawings (neutral dark)
grey[:int(im.shape[0]*0.17)]=False; grey[int(im.shape[0]*0.90):]=False
blob=nd.binary_dilation(grey,iterations=40)
lab,n=nd.label(blob); print('blobs',n)
obj=nd.find_objects(lab)
cells=[(o[0].start,o[1].start,o) for o in obj if (o[0].stop-o[0].start)>150]
cells.sort(key=lambda c:c[0])
rows=[cells[i:i+4] for i in range(0,len(cells),4)]
order=[c for r in rows for c in sorted(r,key=lambda c:c[1])]
print('cells',len(order))
masks=[]
for i,(y,x,o) in enumerate(order):
    m=grey[o]&(lab[o]==lab[o][grey[o]][0] if grey[o].any() else False)
    ys,xs=np.where(m); masks.append((m[ys.min():ys.max()+1,xs.min():xs.max()+1], o[0].start+ys.min(), o[1].start+xs.min()))
    print(i,m.sum(),masks[-1][0].shape)
np.save(S+'masks.npy',np.array([0])) 
import pickle; pickle.dump(masks,open(S+'masks.pkl','wb'))
# pairwise: best translation of prev onto cur by correlation; report fraction of prev ink covered by cur (dilated 6px)
from scipy.signal import fftconvolve
for i in range(1,len(masks)):
    a,b=masks[i-1][0].astype(np.float32),masks[i][0].astype(np.float32)
    bd=nd.binary_dilation(masks[i][0],iterations=8).astype(np.float32)
    c=fftconvolve(bd,a[::-1,::-1],mode='full'); k=np.unravel_index(c.argmax(),c.shape)
    print(i,'prev ink covered by cur: %.2f'%(c.max()/a.sum()),'shift',k[0]-a.shape[0]+1,k[1]-a.shape[1]+1)
