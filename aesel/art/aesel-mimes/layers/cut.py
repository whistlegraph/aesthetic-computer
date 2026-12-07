# cut.py — layer sources → trimmed transparent webps in system/public/aesel/lab/, plus layers.json (boxes in 1024 source space).
from PIL import Image, ImageFilter
import numpy as np, json
OUT="../../../../system/public/aesel/lab/"
meta={}
def save(name,rgba,origin=(0,0),q=86):
    a=np.array(rgba); ys,xs=np.where(a[...,3]>24)
    x0,x1,y0,y1=xs.min(),xs.max()+1,ys.min(),ys.max()+1
    im=Image.fromarray(a[y0:y1,x0:x1]); im.save(OUT+name+".webp",quality=q,method=6,alpha_quality=92)
    meta[name]={"x":int(x0+origin[0]),"y":int(y0+origin[1]),"w":int(x1-x0),"h":int(y1-y0)}
    return im
def greenkey(path):
    a=np.array(Image.open(path).convert("RGB")).astype(np.float32)
    r,g,b=a[...,0],a[...,1],a[...,2]; m=np.maximum(r,b); k=g-m
    alpha=1-np.clip((k-18)/(90-18),0,1)
    g2=np.where(k>0,m+np.clip(k,0,None)*0.0,g)   # despill: clamp G to max(R,B) where green dominates
    out=np.dstack([r,g2,b,alpha*255]).astype(np.uint8)
    im=Image.fromarray(out)
    al=im.getchannel("A").filter(ImageFilter.MinFilter(3)).filter(ImageFilter.GaussianBlur(0.7)); im.putalpha(al)
    return im
def tighten(path,lo=70,hi=215):
    a=np.array(Image.open(path).convert("RGBA")).astype(np.float32)
    a[...,3]=np.clip((a[...,3]-lo)/(hi-lo),0,1)*255
    return Image.fromarray(a.astype(np.uint8))
save("pose-sit",greenkey("pose-sit.png")); save("pose-tripod",greenkey("pose-tripod.png"))
e=tighten("easel.png"); save("easel",e)
# canvas quad: the big near-cream opaque region of the easel
ea=np.array(e).astype(np.int32); cream=(ea[...,3]>200)&(ea[...,0]>225)&(ea[...,1]>215)&(ea[...,2]>195)&(abs(ea[...,0]-ea[...,2])<50)
from PIL import ImageDraw
lab=Image.fromarray((cream*255).astype(np.uint8)).filter(ImageFilter.MinFilter(9)).filter(ImageFilter.MaxFilter(9))
m=np.array(lab)>0; ys,xs=np.where(m)
tl=np.argmin(xs+ys); br=np.argmax(xs+ys); tr=np.argmax(xs-ys); bl=np.argmin(xs-ys)
meta["quad"]=[[int(xs[i]),int(ys[i])] for i in (tl,tr,br,bl)]
# tools: split the sheet by connected blobs in a 3x2 grid
t=tighten("tools.png"); W,H=t.size; names=[["wand","pencil","brush"],["baton","pen","console"]]
for r in range(2):
    for c in range(3):
        cell=t.crop((c*W//3,r*H//2,(c+1)*W//3,(r+1)*H//2)); save("tool-"+names[r][c],cell,(c*W//3,r*H//2))
# tower: crop from the sit base, alpha from distance to the paper colour
b=np.array(Image.open("../gens/base-sit.png").convert("RGB")).astype(np.float32); X0,Y0,X1,Y1=540,80,1024,283
crop=b[Y0:Y1,X0:X1]; paper=np.median(crop.reshape(-1,3),axis=0); d=np.sqrt(((crop-paper)**2).sum(-1))
al=np.clip((d-9)/(40-9),0,1)
# drop the teal cable: teal = G and B well above R
teal=(crop[...,1]-crop[...,0]>18)&(crop[...,2]-crop[...,0]>10); al[teal]=0
tw=Image.fromarray(np.dstack([crop,al*255]).astype(np.uint8)); al2=tw.getchannel("A").filter(ImageFilter.MedianFilter(3)); tw.putalpha(al2)
save("tower",tw,(X0,Y0))
meta["paper"]=[int(v) for v in paper]
json.dump(meta,open("layers.json","w"),indent=1); print(json.dumps(meta))
# debug montage on magenta to show fringe
dbg=Image.new("RGB",(2048,1024),(255,0,255)); x=10
for n in ["pose-sit","pose-tripod","easel","tower","tool-wand","tool-pencil","tool-brush","tool-baton","tool-pen","tool-console"]:
    im=Image.open(OUT+n+".webp").convert("RGBA"); im.thumbnail((400,480))
    if x+im.width>2040: x=10; y=520
    else: y=locals().get("y",10)
    dbg.paste(im,(x,y),im); x+=im.width+12
dbg.save("/private/tmp/claude-501/-Users-jas-aesthetic-computer/c9b40832-7000-4ed2-b452-b2526a9085bb/scratchpad/layers-dbg.jpg",quality=88)
