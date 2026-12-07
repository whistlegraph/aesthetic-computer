# builds board.jpg: the eight story-sketch panels, 4x2, numbered, captions set as real text
from PIL import Image, ImageDraw, ImageFont
P=["sb-1-making","sb-2-liking","sb-3-foaling","sb-4-arrives","sb-5-kit","sb-6-leaving","sb-7-alone","sb-8-herd"]
C=["You're making something in Aesel.","You like it.","/foal poster","A foal: a small program just for that.","It keeps what worked: what to ask, what to make.","It runs on its own, and still leans on Aesel.",'./poster "rooftop karaoke"',"Aesel moves on. The foals keep working."]
W,H=840,560; G=36; CAP=92; M=48
bw=M*2+W*4+G*3; bh=M*2+(H+CAP)*2+G
b=Image.new("RGB",(bw,bh),(246,238,222)); d=ImageDraw.Draw(b)
f=ImageFont.truetype("/System/Library/Fonts/Supplemental/Georgia.ttf",36); fn=ImageFont.truetype("/System/Library/Fonts/Supplemental/Arial.ttf",24)
mono=ImageFont.truetype("/System/Library/Fonts/Menlo.ttc",32)
for i,(p,c) in enumerate(zip(P,C)):
    x=M+(i%4)*(W+G); y=M+(i//4)*(H+CAP+G)
    im=Image.open(f"sketch/{p}.png").convert("RGB").resize((W,H),Image.LANCZOS)
    d.rectangle((x+5,y+6,x+W+5,y+H+6),fill=(222,211,190)); b.paste(im,(x,y)); d.rectangle((x,y,x+W-1,y+H-1),outline=(90,60,90),width=2)
    d.ellipse((x+12,y+12,x+52,y+52),fill=(74,42,82)); d.text((x+32,y+32),str(i+1),font=fn,fill=(246,238,222),anchor="mm")
    d.text((x+W/2,y+H+CAP/2+4),c,font=mono if c[0] in "./" else f,fill=(74,42,82),anchor="mm")
b.save("board.jpg",quality=84,optimize=True); print(b.size)
