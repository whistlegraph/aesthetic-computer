# cut-arm.py — split each keyed pose into a body (raised foreleg cut away) and that foreleg as its own cut-out.
# No generation: the foreleg is masked out of the pose. The foreleg layer sits BEHIND the body and runs a little
# way in under it, so a few degrees of swing about the shoulder never opens a gap. Boxes are in 1024 source space.
from PIL import Image, ImageDraw, ImageFilter
import numpy as np, json
OUT="../../../../system/public/aesel/lab/"
ARM={ # cut: x of the straight cut across the upper arm; poly: the arm beyond the cut; pivot: shoulder; hoof: hoof centre
 "sit":   {"cut":440,"poly":[(440,650),(520,640),(600,640),(600,720),(520,762),(480,792),(440,792)],"pivot":(436,738),"hoof":(530,675),"tuck":16},
 "tripod":{"cut":530,"poly":[(530,585),(600,566),(628,553),(640,538),(722,538),(722,650),(600,660),(530,694)],"pivot":(526,632),"hoof":(690,590),"tuck":16},
}
def greenkey(path):
    a=np.array(Image.open(path).convert("RGB")).astype(np.float32); r,g,b=a[...,0],a[...,1],a[...,2]; m=np.maximum(r,b); k=g-m
    alpha=1-np.clip((k-18)/(90-18),0,1); g2=np.where(k>0,m,g)
    im=Image.fromarray(np.dstack([r,g2,b,alpha*255]).astype(np.uint8))
    im.putalpha(im.getchannel("A").filter(ImageFilter.MinFilter(3)).filter(ImageFilter.GaussianBlur(0.7))); return im
def trim(im):
    a=np.array(im); ys,xs=np.where(a[...,3]>24); box=(int(xs.min()),int(ys.min()),int(xs.max())+1,int(ys.max())+1); return im.crop(box),box
meta={}
for pose,A in ARM.items():
    full=greenkey(f"pose-{pose}.png"); _,pbox=trim(full)
    m=Image.new("L",full.size,0); ImageDraw.Draw(m).polygon(A["poly"],fill=255)
    # body: the pose with the arm polygon removed
    body=full.copy(); ba=np.array(body.getchannel("A")).astype(np.float32)*(1-np.array(m.filter(ImageFilter.GaussianBlur(0.8)))/255.0)
    body.putalpha(Image.fromarray(ba.astype(np.uint8)))
    # thin leftovers of the arm's outline just outside the polygon: open the alpha in a band round it
    band=np.array(m.filter(ImageFilter.MaxFilter(25)))>0
    opened=np.array(body.getchannel("A").filter(ImageFilter.MinFilter(9)).filter(ImageFilter.MaxFilter(9)))
    ba2=np.array(body.getchannel("A")); ba2[band]=np.minimum(ba2[band],opened[band]); body.putalpha(Image.fromarray(ba2))
    # foreleg: the arm polygon plus a tuck strip inside the cut, its inner edge feathered
    ys=[p[1] for p in A["poly"] if p[0]==A["cut"]]; t=Image.new("L",full.size,0)
    ImageDraw.Draw(t).rectangle([A["cut"]-A["tuck"],min(ys)+6,A["cut"]+2,max(ys)-6],fill=255)
    am=np.maximum(np.array(m),np.array(t.filter(ImageFilter.GaussianBlur(2.5))))
    arm=full.copy(); arm.putalpha(Image.fromarray((np.array(full.getchannel("A")).astype(np.float32)*am/255).astype(np.uint8)))
    bim,bbox=trim(body); aim,abox=trim(arm)
    bim.save(OUT+f"body-{pose}.webp",quality=86,method=6,alpha_quality=92); aim.save(OUT+f"arm-{pose}.webp",quality=88,method=6,alpha_quality=92)
    meta[pose]={"pose":pbox,"body":bbox,"arm":abox,"pivot":A["pivot"],"hoof":A["hoof"]}
json.dump(meta,open("arm.json","w"),indent=1); print(json.dumps(meta))
# seam check at 900px: arm behind body at rest and swung ±6°
S="/private/tmp/claude-501/-Users-jas-aesthetic-computer/c9b40832-7000-4ed2-b452-b2526a9085bb/scratchpad/lab/"
tiles=[]
for pose,A in ARM.items():
    b=Image.open(OUT+f"body-{pose}.webp").convert("RGBA"); a=Image.open(OUT+f"arm-{pose}.webp").convert("RGBA"); M=meta[pose]
    for deg in (0,6,-8):
        c=Image.new("RGBA",(1024,1024),(253,235,220,255)); layer=Image.new("RGBA",(1024,1024),(0,0,0,0)); layer.paste(a,M["arm"][:2])
        layer=layer.rotate(deg,center=A["pivot"],resample=Image.BICUBIC); c.alpha_composite(layer); bl=Image.new("RGBA",(1024,1024),(0,0,0,0)); bl.paste(b,M["body"][:2]); c.alpha_composite(bl)
        px,py=A["pivot"]; tiles.append(c.crop((px-170,py-200,px+280,py+250)).resize((600,600),Image.LANCZOS))
sh=Image.new("RGB",(1800,1200)); [sh.paste(t.convert("RGB"),((i%3)*600,(i//3)*600)) for i,t in enumerate(tiles)]; sh.save(S+"seam.jpg",quality=88)
