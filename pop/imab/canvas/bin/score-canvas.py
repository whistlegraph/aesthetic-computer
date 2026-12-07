import sys, numpy as np
from PIL import Image, ImageFilter
G='/Users/jas/aesthetic-computer/pop/imab/cover/'
OUT=sys.argv[1]
code=open(G+'bin/new-stroke.py').read().split('\nnew=[np.pad')[0]
sys.argv=['x',G+'gens/remaster-gptimage.png','unused']
exec(code)   # gives im, masks [(mk,y,x)], register, PAD, u, nd
assert len(masks)==20
big=Image.open(G+'gens/newstroke-hot-3000.jpg').convert('RGB'); K=big.size[0]/2048
# chain registrations: canvas = A_i*q + B_i for q in cell-i padded coords (y,x)
A=[np.array([1.,1.])]; B=[np.array([0.,0.])]
for i in range(1,20):
    cur=np.pad(masks[i][0],PAD); prev=np.pad(masks[i-1][0],PAD)
    sc,sy,sx,dy,dx=register(prev,cur); s=np.array([sy,sx]); d=np.array([dy,dx],float)
    A.append(A[-1]/s); B.append(B[-1]-A[-1]*d)   # A[-1] here is already the new A_i = A_{i-1}/s
    print(i+1,'s %.2f %.2f d %d %d score %.3f'%(sy,sx,dy,dx,sc),'A',A[-1].round(2))
# union bbox on the chain canvas
lo=np.array([1e9,1e9]); hi=-lo
for (mk,y,x),a,b in zip(masks,A,B):
    h,w=mk.shape; p0=a*PAD+b; p1=a*(np.array([h,w])+PAD)+b
    lo=np.minimum(lo,p0); hi=np.maximum(hi,p1)
W,H=720,1280; CW,CH=600,720; cx,cy=W/2,H/2
fit=min(520/(hi[1]-lo[1]),640/(hi[0]-lo[0])); print('union',lo,hi,'fit',fit)
off=np.array([cy,cx])-fit*(lo+hi)/2
# background: floral strip, enlarged + blurred
src=Image.open(G+'gens/remaster-gptimage.png').convert('RGB')
bg=src.crop((0,560,250,560+int(250*16/9))).resize((W,H),Image.LANCZOS).filter(ImageFilter.GaussianBlur(7))
bg=Image.eval(bg,lambda v:int(v*0.88))
# paper card with soft shadow
paper=tuple(int(v) for v in np.median(np.asarray(src)[400:460,560:700].reshape(-1,3),0)); print('paper',paper)
sh=Image.new('L',(W,H),0); x0,y0=int(cx-CW/2),int(cy-CH/2)
sh.paste(150,(x0+6,y0+10,x0+CW+6,y0+CH+10)); sh=sh.filter(ImageFilter.GaussianBlur(14))
base=Image.composite(Image.new('RGB',(W,H),(20,30,50)),bg,sh)
# paper texture: a clean patch of the real paper margin, tiled softly -> just flat + faint noise
rng=np.random.default_rng(1); card=np.clip(np.array(paper)[None,None]+rng.normal(0,1.6,(CH,CW,1)),0,255).astype(np.uint8)
base.paste(Image.fromarray(card),(x0,y0))
for i,((mk,y,x),a,b) in enumerate(zip(masks,A,B)):
    h,w=mk.shape; m=28
    box=(int((x-m)*K),int((y-m)*K),int((x+w+m)*K),int((y+h+m)*K))
    crop=big.crop(box)
    al=np.zeros((h+2*m,w+2*m),np.float32); al[m:m+h,m:m+w]=nd.binary_dilation(np.pad(mk,6),iterations=6)[6:-6,6:-6] if False else mk
    al=nd.binary_dilation(al>0,iterations=7).astype(np.float32); al=nd.gaussian_filter(al,2.0)
    alim=Image.fromarray((np.clip(al,0,1)*255).astype(np.uint8)).resize(crop.size,Image.BILINEAR)
    # crop pixel c (x,y) -> cell padded coords q = c/K - m + PAD -> canvas = fit*(a*q+b)+off
    # PIL affine wants canvas->crop: cxp = ((X-off_x)/fit - b_x)/a_x - PAD + m)*K
    ax,ay=a[1],a[0]; bx,by=b[1],b[0]
    coef=(K/(fit*ax),0,K*((-off[1]/fit-bx)/ax-PAD+m), 0,K/(fit*ay),K*((-off[0]/fit-by)/ay-PAD+m))
    lay=crop.transform((W,H),Image.AFFINE,coef,Image.BICUBIC)
    la=alim.transform((W,H),Image.AFFINE,coef,Image.BILINEAR)
    fr=base.copy(); fr.paste(lay,(0,0),la)
    fr.save(f'{OUT}/c{i+1:02d}.png')
print('ok')
