"""Colour only the stroke each cell adds to the one before it, on the paper score.

Each of the 20 drawings is the previous drawing plus one new stroke, redrawn by hand. So the
previous cell is registered onto the current one (scale + shift), and the ink in the current
cell that sits far from any old ink is the new stroke.
usage: new-stroke.py IN.png OUT_PREFIX
"""
import sys, numpy as np
from PIL import Image
from scipy import ndimage as nd
from scipy.signal import fftconvolve
src,out=sys.argv[1],sys.argv[2]
im=np.asarray(Image.open(src).convert('RGB')).astype(np.float32)/255
N=im.shape[0]; u=N/2048
mx=im.max(-1); mn=im.min(-1)
green=(im[...,1]>im[...,0]+0.15)&(im[...,1]>im[...,2]+0.15)
gy,gx=np.where(nd.binary_opening(green,iterations=1))
# the ruled border: longest green runs
rows=np.where(green.sum(1)>N*0.3)[0]; cols=np.where(green.sum(0)>N*0.3)[0]
top,bot,left,right=rows.min(),rows.max(),cols.min(),cols.max()
print('border',top,bot,left,right)
dark=(mx<0.42)&((mx-mn)<0.18)
inside=np.zeros_like(dark); m=int(22*u); inside[top+m:bot-m,left+m:right-m]=True
ink=dark&inside
blob=nd.binary_dilation(ink,iterations=int(7*u))
lab,n=nd.label(blob); objs=nd.find_objects(lab)
cells=[(o,j+1) for j,o in enumerate(objs) if (o[0].stop-o[0].start)>115*u and (o[1].stop-o[1].start)>60*u]
cells.sort(key=lambda c:c[0][0].start)
print('drawings found',len(cells))
order=[]
for r in range(0,len(cells),5): order+=sorted(cells[r:r+5],key=lambda c:c[0][1].start)
masks=[]
for o,j in order:
    mk=ink[o]&(lab[o]==j)
    il,inn=nd.label(mk,structure=np.ones((3,3)))
    if inn>1:
        ar=nd.sum(mk,il,range(1,inn+1)); main=nd.find_objects(il)[int(np.argmax(ar))]
        for q,sl in enumerate(nd.find_objects(il)):
            if sl[0].start>=main[0].stop-4*u: mk[il==q+1]=False   # sits under the drawing: a letter
    ys,xs=np.where(mk)
    masks.append((mk[ys.min():ys.max()+1,xs.min():xs.max()+1],o[0].start+ys.min(),o[1].start+xs.min()))
PAD=int(90*u); T=13*u
WIN={3:(0.80,1,0,0.20,'ink'), 4:(0,1,0,0.085,'auto'), 5:(0.86,1,0,0.34,'ink'), 9:(0,1,0.86,1,'auto'), 10:(0,0.6,0.80,1,'auto'), 11:(0.25,0.8,0.08,0.30,'auto'),
     12:(0.30,1,0.64,0.745,'auto'), 13:(0,0.5,0.15,0.9,'auto'), 14:(0.45,1,0.15,0.9,'auto'),
     15:(0,0.295,0.20,0.37,'auto'), 16:(0.62,1,0.15,0.50,'auto'), 17:(0.38,0.64,0.80,1,'auto'),
     18:(0,1,0,0.2,'dot-only'), 19:(0,1,0,0.2,'dot-right'), 20:(0,1,0,0.25,'dot-low')}
LINE={11:[(0.40,0.247),(0.638,0.194)],                                     # neck line only, not the lobe it meets
      12:[(0.243,0.756),(0.459,0.724),(0.649,0.703)],                       # waist line, junction to junction
      13:[(0.405,0.225),(0.412,0.356),(0.385,0.613),(0.351,0.755)],           # body line, up to the crossing
      16:[(0.672,0.369),(0.832,0.2865)]}                                      # right arm, from the body line
def traced(cur,pts,r=None):
    r=r or 6*u; H,Wd=cur.shape[0]-2*PAD,cur.shape[1]-2*PAD
    P=[np.array([PAD+fy*H,PAD+fx*Wd]) for fx,fy in pts]
    yy,xx=np.mgrid[:cur.shape[0],:cur.shape[1]].astype(np.float32); hit=np.zeros(cur.shape,bool)
    for k,(a_,b_) in enumerate(zip(P[:-1],P[1:])):
        d=b_-a_; L2=(d**2).sum(); t=((yy-a_[0])*d[0]+(xx-a_[1])*d[1])/L2
        perp=np.hypot(yy-(a_[0]+t*d[0]),xx-(a_[1]+t*d[1])); hit|=(t>=0)&(t<=1)&(perp<=r)
        if k>0: hit|=np.hypot(yy-a_[0],xx-a_[1])<=r                         # fill the joint
    return cur&hit
def window(shape,w):
    H,Wd=shape[0]-2*PAD,shape[1]-2*PAD; m=np.zeros(shape,bool)
    m[PAD+int(w[2]*H):PAD+int(np.ceil(w[3]*H)),PAD+int(w[0]*Wd):PAD+int(np.ceil(w[1]*Wd))]=True; return m
def isolated(cur,w,pick):
    il,inn=nd.label(cur,structure=np.ones((3,3))); ar=nd.sum(cur,il,range(1,inn+1)); sl=nd.find_objects(il)
    wm=window(cur.shape,w)
    small=[q for q in range(inn) if ar[q]<0.03*ar.max() and wm[sl[q][0].start,sl[q][1].start]]
    if not small: return np.zeros_like(cur)
    if pick=='dot-right': q=max(small,key=lambda q:sl[q][1].start)
    elif pick=='dot-low': q=max(small,key=lambda q:sl[q][0].start)
    else: q=max(small,key=lambda q:ar[q])
    return il==q+1
def register(prev,cur):
    cb=nd.gaussian_filter(cur.astype(np.float32),5*u); best=None
    for sy in np.arange(0.86,1.20,0.03):
      for sx in (sy-0.06,sy,sy+0.06):
        p=nd.zoom(prev.astype(np.float32),(sy,sx),order=1); pb=nd.gaussian_filter(p,5*u)
        c=fftconvolve(cb,pb[::-1,::-1],mode='full'); k=np.unravel_index(c.argmax(),c.shape)
        sc=c.max()/np.sqrt((pb**2).sum())
        if best is None or sc>best[0]: best=(sc,sy,sx,k[0]-p.shape[0]+1,k[1]-p.shape[1]+1)
    return best

# ---- snap a rough "new ink" seed to whole strokes: skeleton branches cut at junctions and sharp corners
def thin(m):
    m=m.copy().astype(np.uint8)
    def nb(a): return [np.roll(a,(-1,0),(0,1)),np.roll(a,(-1,-1),(0,1)),np.roll(a,(0,-1),(0,1)),np.roll(a,(1,-1),(0,1)),
                       np.roll(a,(1,0),(0,1)),np.roll(a,(1,1),(0,1)),np.roll(a,(0,1),(0,1)),np.roll(a,(-1,1),(0,1))]
    while True:
        ch=False
        for step in (0,1):
            P=nb(m); B=sum(P); A=sum(((P[k]==0)&(P[(k+1)%8]==1)) for k in range(8))
            if step==0: c=(P[0]*P[2]*P[4]==0)&(P[2]*P[4]*P[6]==0)
            else:       c=(P[0]*P[2]*P[6]==0)&(P[0]*P[4]*P[6]==0)
            d=(m==1)&(B>=2)&(B<=6)&(A==1)&c
            if d.any(): m[d]=0; ch=True
        if not ch: return m.astype(bool)
def order(pts):
    """walk a branch's pixels end to end"""
    S_=set(map(tuple,pts)); deg={q:sum((q[0]+a,q[1]+b) in S_ for a in(-1,0,1) for b in(-1,0,1) if (a,b)!=(0,0)) for q in S_}
    start=min(S_,key=lambda q:deg[q]); path=[start]; S_.remove(start)
    while S_:
        y,x=path[-1]; nx=[(y+a,x+b) for a,b in((0,1),(1,0),(0,-1),(-1,0),(1,1),(1,-1),(-1,1),(-1,-1)) if (y+a,x+b) in S_]
        if not nx: break
        path.append(nx[0]); S_.remove(nx[0])
    return np.array(path)
def strokes_of(cur):
    sk=thin(cur); k8=np.ones((3,3)); deg=nd.convolve(sk.astype(int),k8,mode='constant')-1
    junc=sk&(deg>=3); br=sk&~nd.binary_dilation(junc,structure=k8)
    bl,bn=nd.label(br,structure=k8); seg=np.zeros(cur.shape,np.int32); nid=0; s_=max(5,int(8*u))
    for b in range(1,bn+1):
        path=order(np.argwhere(bl==b)); n_=len(path); cuts=[0]
        if n_>3*s_:
            a=path[s_:-s_]-path[:-2*s_]; c=path[2*s_:]-path[s_:-s_]
            ang=np.degrees(np.arccos(np.clip((a*c).sum(1)/(np.linalg.norm(a,axis=1)*np.linalg.norm(c,axis=1)+1e-6),-1,1)))
            k=0
            while k<len(ang):
                if ang[k]>52:
                    j=k+int(np.argmax(ang[k:k+2*s_])); cuts.append(j+s_); k=j+2*s_
                else: k+=1
        cuts.append(n_)
        for a_,b_ in zip(cuts[:-1],cuts[1:]):
            nid+=1; q=path[a_:b_]; seg[q[:,0],q[:,1]]=nid
    return seg,nid
def snap(cur,seed,win=None):
    if not seed.any(): return seed
    seg,nid=strokes_of(cur)
    if nid==0: return seed
    near=nd.binary_dilation(seed,iterations=max(1,int(3*u)))
    tot=nd.sum(seg>0,seg,range(1,nid+1)); hit=nd.sum(near&(seg>0),seg,range(1,nid+1))
    if win is not None:
        inw=nd.sum(win&(seg>0),seg,range(1,nid+1))
    keep=[j+1 for j in range(nid) if tot[j]>0 and hit[j]/tot[j]>=(0.40 if tot[j]>=4*u else 0.75) and (win is None or inw[j]/tot[j]>=0.5)]
    if not keep: return seed
    _,(iy,ix)=nd.distance_transform_edt(seg==0,return_indices=True)
    return cur&np.isin(seg[iy,ix],keep)
new=[np.pad(masks[0][0],PAD)]
for i in range(1,len(masks)):
    cur=np.pad(masks[i][0],PAD); prev=np.pad(masks[i-1][0],PAD)
    sc,sy,sx,dy,dx=register(prev,cur)
    p=nd.zoom(prev.astype(np.float32),(sy,sx),order=0)>0.5
    W=np.zeros(cur.shape,bool)
    y0,x0=max(dy,0),max(dx,0); y1,x1=min(dy+p.shape[0],cur.shape[0]),min(dx+p.shape[1],cur.shape[1])
    W[y0:y1,x0:x1]=p[y0-dy:y1-dy,x0-dx:x1-dx]
    dist=nd.distance_transform_edt(~W)
    w=WIN.get(i+1)
    if i+1 in LINE: new.append(traced(cur,LINE[i+1])); print(i+1,'traced',int(new[-1].sum())); continue
    if w and w[4].startswith('dot'): new.append(isolated(cur,w,w[4])); print(i+1,w[4],int(new[-1].sum())); continue
    if w and w[4]=='ink': new.append(snap(cur,cur&window(cur.shape,w),window(cur.shape,w))); print(i+1,'window ink',int(new[-1].sum())); continue
    cand=cur&(dist>T*0.6)
    if w: cand&=window(cur.shape,w)
    cl,cn=nd.label(cand,structure=np.ones((3,3)))
    if cn==0: new.append(np.zeros_like(cur)); print(i+1,'nothing'); continue
    idx=range(1,cn+1)
    mass=np.array(nd.sum(np.clip(dist-T*0.5,0,None),cl,idx)); far=np.array(nd.maximum(dist,cl,idx))
    keep=[j+1 for j in range(cn) if mass[j]>=0.30*mass.max()]
    seed=np.isin(cl,keep)
    grown=nd.binary_dilation(seed,iterations=int(T),mask=cur&(dist>3*u)&(window(cur.shape,w) if w else True))
    new.append(snap(cur,grown)|(grown if w is None else False))   # free curves keep their seed: thinning spurs must not punch holes
    print(i+1,'scale %.2f/%.2f'%(sy,sx),'comps',cn,'kept',len(keep),'px',int(grown.sum()),'far %.0f'%far.max())
import os
if os.environ.get('NEWSTROKE_DEBUG'):                    # per-cell sheet: ink grey, new stroke pink, skeleton segments, 0.1 grid
    for ci in map(int,os.environ['NEWSTROKE_DEBUG'].split(',')):
        cur=np.pad(masks[ci-1][0],PAD); seg,nid=strokes_of(cur); H,Wd=cur.shape[0]-2*PAD,cur.shape[1]-2*PAD
        rgb=np.full(cur.shape+(3,),255,np.uint8); rgb[cur]=(190,190,190); rgb[new[ci-1]]=(255,120,200)
        rng=np.random.default_rng(1); pal=rng.integers(0,200,(nid+1,3)); pal[0]=0
        sk=seg>0; rgb[sk]=pal[seg[sk]]
        for f in np.arange(0,1.01,0.1):
            rgb[PAD+int(f*H)-1:PAD+int(f*H)+1,:]=(120,200,255); rgb[:,PAD+int(f*Wd)-1:PAD+int(f*Wd)+1]=(120,200,255)
        Image.fromarray(rgb).resize((rgb.shape[1]*3,rgb.shape[0]*3),Image.NEAREST).save(f'{out}-debug-{ci}.png')
        print('debug',ci,'H',H,'W',Wd,'segments',nid)
L=(im@np.array([.299,.587,.114],dtype=np.float32))
for name,c in (('hot',(1.0,0.0,0.62)),('cyan',(0.0,0.70,1.0)),('lipstick',(1.0,0.04,0.16)),('magenta',(0.93,0.05,0.62)),('red',(0.90,0.08,0.10)),('blue',(0.08,0.25,0.95))):
    o=im.copy(); c=np.array(c,dtype=np.float32)
    for (mk,y,x),nw in zip(masks,new):
        nw=nw[PAD:-PAD,PAD:-PAD]; h,w=mk.shape
        soft=nd.gaussian_filter(nd.binary_dilation(nw,iterations=max(1,int(2*u))).astype(np.float32),1.0*u)
        reg=o[y:y+h,x:x+w]; l=L[y:y+h,x:x+w][...,None]
        paper=0.93
        t=np.clip((paper-l)/(paper-0.08),0,1)           # ink darkness, keeps the pen texture
        if name in ('hot','cyan','lipstick'):                                 # flat, fully saturated ink: no dark core
            t2=np.clip(t*1.6,0,1)**0.6; col=(1-t2)*np.array([paper]*3)+t2*c
        else:
            col=(1-t)*np.array([paper]*3)+t*c*(0.75+0.25*l/np.maximum(l.max(),1e-3))
        a=soft[...,None]*(t>0.12)
        o[y:y+h,x:x+w]=reg*(1-a)+col*a
    Image.fromarray((np.clip(o,0,1)*255+.5).astype(np.uint8)).save(f'{out}-{name}.png')
print('done')
