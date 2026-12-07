import numpy as np, colorsys, pickle
from PIL import Image
from scipy import ndimage as nd
from scipy.signal import fftconvolve
S='/private/tmp/claude-501/s/519704678517/scratchpad/'
masks=pickle.load(open(S+'masks.pkl','rb'))
PAD=140
def pad(m): return np.pad(m,PAD)
def register(prev,cur):
    """best (scale, dy, dx) taking prev's padded frame into cur's padded frame"""
    cb=nd.gaussian_filter(cur.astype(np.float32),7); best=None
    for s in np.arange(0.84,1.22,0.03):
        p=nd.zoom(prev.astype(np.float32),s,order=1)
        pb=nd.gaussian_filter(p,7)
        c=fftconvolve(cb,pb[::-1,::-1],mode='full'); k=np.unravel_index(c.argmax(),c.shape)
        score=c.max()/np.sqrt((pb**2).sum())
        if best is None or score>best[0]: best=(score,s,k[0]-p.shape[0]+1,k[1]-p.shape[1]+1)
    return best
labels=[]  # per cell: int image in padded frame, 0 none, k = stroke k (1-based)
m0=pad(masks[0][0]); labels.append(m0.astype(np.int32))
T=20
for i in range(1,20):
    cur=pad(masks[i][0]); prevL=labels[i-1]; prev=prevL>0
    sc,s,dy,dx=register(prev,cur)
    # warp prev labels into cur frame (nearest)
    pl=nd.zoom(prevL,s,order=0)
    W=np.zeros(cur.shape,np.int32)
    y0,x0=max(dy,0),max(dx,0); y1,x1=min(dy+pl.shape[0],cur.shape[0]),min(dx+pl.shape[1],cur.shape[1])
    W[y0:y1,x0:x1]=pl[y0-dy:y1-dy,x0-dx:x1-dx]
    dist,(iy,ix)=nd.distance_transform_edt(W==0,return_indices=True)
    near=W[iy,ix]
    L=np.where(cur,near,0)
    cand=cur&(dist>T)
    # keep real new strokes: components of far ink, grown back along the ink toward old strokes
    lab,n=nd.label(cand,structure=np.ones((3,3)))
    if n:
        area=nd.sum(cand,lab,range(1,n+1)); far=nd.maximum(dist,lab,range(1,n+1))
        keep=[j+1 for j in range(n) if area[j]>=max(60,0.18*area.max()) or far[j]>T*1.6]
        new=np.isin(lab,keep)
        grown=nd.binary_dilation(new,iterations=T-6,mask=cur&(dist>6))
        L[grown]=i+1
    else: grown=np.zeros_like(cur)
    labels.append(L)
    print(i+1,'reg score %.3f scale %.2f'%(sc,s),'new px',int(grown.sum()),'comps',n)
pickle.dump(labels,open(S+'labels.pkl','wb'))
im=np.asarray(Image.open(S+'cdn/score.png').convert('RGB')).copy()
def col(k): 
    h=(0.52+0.618*k)%1; r,g,b=colorsys.hsv_to_rgb(h,0.85,0.85); return (int(r*255),int(g*255),int(b*255))
for i,(m,gy,gx) in enumerate(masks):
    L=labels[i][PAD:-PAD,PAD:-PAD]
    reg=im[gy:gy+m.shape[0],gx:gx+m.shape[1]]
    for k in np.unique(L[L>0]): reg[L==k]=col(k)
Image.fromarray(im).save(S+'score-strokes-v1.png'); Image.fromarray(im).resize((1300,1682),Image.LANCZOS).save(S+'score-strokes-v1-prev.jpg',quality=88)
