# Builds rax-io.tex (the diagram poster) from figures/rax-io-v1.tex (the detailed sheet the cards are also made from).
import re
import os
D=os.path.dirname(os.path.dirname(os.path.abspath(__file__)))+'/'
s=open(D+'figures/rax-io-v1.tex').read()
def between(a,b,start=0):
    i=s.index(a,start); j=s.index(b,i); return s[i:j]
pre=s[:s.index('\\begin{tikzpicture}[remember picture,overlay,x=1in,y=-1in,shift={(current page.north west)}]')]
head=between('  % head band','  % columns')
pad=between('\\begin{tikzpicture}[x=0.78in,y=0.78in,line join=round,line cap=round,','\\end{center}')
pad=pad[:pad.rindex('\\end{tikzpicture}')]+'\\end{tikzpicture}'
PC={'LT':'clook','LB':'acdark','RT':'cuse','RB':'clock','Xbox':'thdim','LS':'cmove','L3':'cmove','Y':'ccam','B':'acdark','A':'cjump','X':'cdrop','VIEW':'cprompt','START':'clist','D-pad':'cbike','RS':'clook'}
_pl=[]
for ln_ in pad.split('\n'):
    m_=re.search(r'\\node\[nm,[^\]]*\] at \([^)]*\) \{([^}]*)\};',ln_)
    if m_ and m_.group(1) in PC:
        c_=PC[m_.group(1)]+'!85!black'
        ln_=ln_.replace('\\node[nm,','\\node[nm,text='+c_+',').replace('\\node[fn,','\\node[fn,text='+c_+',').replace('\\draw[ld]','\\draw[ld,draw='+c_+']')
    _pl.append(ln_)
pad='\n'.join(_pl)
t0=s.index('\\begin{blk}{11.1in}{17.36in}{13.42in}'); trk=s[s.index('\\begin{tikzpicture}',t0):s.index('\\end{tikzpicture}',t0)]+'\\end{tikzpicture}'
cmd=between('\\begin{code}\n\\{ \\ck{type}: \\cs{\'input\'}','\\end{code}')+'\\end{code}'
snap=between('\\begin{code}\n\\{ \\ck{type}: \\cs{\'snapshot\'}','\\end{code}')+'\\end{code}'
o0=s.index('\\begin{blk}{5.86in}{29.38in}{4.62in}'); OUT=s[o0:s.index('\\end{blk}',o0)]
outp=['\\card{'+p for p in OUT.split('\\card{')[1:]]
IN=between('\\begin{blk}{5.86in}{0.78in}{4.62in}','\\end{blk}')
_nm=lambda p: re.search(r"\}\{([^{}]+)\}\n",p).group(1)
inp={_nm(p):p for p in ['\\card{'+q for q in IN.split('\\card{')[1:]]}
_ag=inp['Agents']; inp['Agents']=_ag[:_ag.index('{Agents}\n')+9]+'ask an agent to walk, look, use and talk for you'
also='\n'.join(inp[k] for k in ['Glass','Headset and hands','Microphone','Agents'])

# ---- keyboard map ----
U=2.14
rows=[
 [('esc',1,'cprompt','prompt'),('`',1,'acdark','debug'),('1',1),('2',1),('3',1),('4 \\$',1,'clist','\\$ list'),('5',1),('6',1),('7',1),('8',1),('9',1),('0',1),('-',1),('del',2,'cdrop','remove')],
 [('tab',1.5,'acdark','wrist'),('q',1),('w',1,'cmove','move'),('e',1,'cuse','use'),('r',1,'acdark','wrist'),('t',1,'cchat','chat'),('y',1,'ccam','camera'),('u',1),('i',1),('o',1),('p',1,'ccam','drone'),('[',1,'clock','target'),(']',1,'clock','target'),('\\textbackslash',1.5)],
 [('caps',1.8,'clock','lock on'),('a',1,'cmove','move'),('s',1,'cmove','move'),('d',1,'cmove','move'),('f',1,'cuse','fire'),('g',1,'cbuild','build'),('h',1),('j',1),('k',1),('l',1),(';',1),("'",1),('enter',2.2,'cchat','chat')],
 [('shift',2.3,'acdark','crouch'),('z',1,'clook','zoom'),('x',1,'cdrop','drop'),('c',1,'acdark','crouch'),('v',1,'ccam','camera'),('b',1,'cbike','ride'),('n',1),('m',1,'acdark','talk'),(',',1),('.',1),('/ ?',1,'acdark','all keys'),('shift',2.7)],
 [('ctrl',1.5,'acdark','crouch'),('alt',1.5,'cmove','walk'),('cmd',1.5),('space',6,'cjump','jump'),None,('\\dl',1,'clook','look'),('\\dd',1,'clook','look'),('\\du',1,'clook','look'),('\\dr',1,'clook','look')],
]
def keyboard(lo=-1,hi=99,word=17,letter=34,space=6):
    kb=["\\begin{tikzpicture}[x=1in,y=-1in]"]
    for r,row in enumerate(rows):
        x=0
        for k in row:
            if k is None: x+=0.5*U; continue
            lab,w=k[0],k[1]; W=w*U; g=0.07
            Wd=(space*U if lab=='space' else W)
            x0,y0,x1,y1=x+g,r*U+g,x+Wd-g,(r+1)*U-g; cx=(x0+x1)/2
            x+=W
            if not (lo<=cx/U<hi): continue
            if len(k)>2:
                c,wd=k[2],k[3]
                kb.append("\\fill[%s!16!white,draw=%s,line width=3pt,rounded corners=9pt] (%.3f,%.3f) rectangle (%.3f,%.3f);"%(c,c,x0,y0,x1,y1))
                kb.append("\\node[anchor=center,inner sep=0pt,text=%s!80!black,font=\\ttfamily\\bfseries\\fontsize{%d}{%d}\\selectfont] at (%.3f,%.3f) {%s};"%(c,letter,letter,cx,y0+0.42,lab))
                kb.append("\\node[anchor=center,inner sep=0pt,text=%s!80!black,font=\\bfseries\\fontsize{%d}{%d}\\selectfont] at (%.3f,%.3f) {%s};"%(c,word,word,cx,y1-0.26,wd))
            else:
                kb.append("\\fill[white,draw=panelrule,line width=1pt,rounded corners=9pt] (%.3f,%.3f) rectangle (%.3f,%.3f);"%(x0,y0,x1,y1))
                kb.append("\\node[anchor=center,inner sep=0pt,text=panelrule!70!black,font=\\ttfamily\\fontsize{22}{22}\\selectfont] at (%.3f,%.3f) {%s};"%(cx,(y0+y1)/2,lab))
    kb.append("\\end{tikzpicture}")
    return '\n'.join(kb)
kb=keyboard(word=25,letter=50)
U=1.475

def flow(tw=8.4,big=30,small=22,gap=1.22,h=0.98):
    N=[("a hand","keys, pad, glass, headset, agent"),("a command","one a tick: where you look, where you move, what you press"),("the wire","at most 12 commands a message"),("the server","runs each command once, in order, 60 times a second"),("a snapshot","every tick, to all 16 seats and everyone looking on"),("your screen","replays what the server has not answered yet"),("out","picture, HUD, sound, rumble, tape")]
    o=["\\begin{tikzpicture}[x=1in,y=-1in,st/.style={draw=inkwire,line width=2.4pt,rounded corners=10pt,fill=white,align=center,inner sep=7pt,minimum height=%sin,text width=%sin,font=\\fontsize{%d}{%d}\\selectfont,text=acdark},ar/.style={-{Triangle[length=12pt,width=12pt]},line width=3.4pt,draw=inkwire}]"%(h,tw,small,small+5)]
    for i,(a,b) in enumerate(N):
        o.append("\\node[st] (n%d) at (0,%.3f) {{\\bfseries\\color{inkwire}\\fontsize{%d}{%d}\\selectfont %s}\\\\ %s};"%(i,i*gap,big,big+4,a,b))
    for i in range(len(N)-1): o.append("\\draw[ar] (n%d) -- (n%d);"%(i,i+1))
    o.append("\\end{tikzpicture}")
    return '\n'.join(o)


def course(sx=1.0,sy=1.0,fs=1.0,wheels=True):
    o=[r"""\begin{tikzpicture}[x=@SXin,y=@SYin,line cap=round,line join=round,
  gr/.style={draw=inktrk!35!white,line width=4pt},
  pth/.style={draw=inktrk,line width=5.5pt},
  nm/.style={font=\bfseries\fontsize{@F28}{@F28}\selectfont,text=inktrk!85!black,inner sep=1pt,anchor=base},
  sb/.style={font=\fontsize{@F17}{@F19}\selectfont,text=acdark,inner sep=1pt,anchor=base},
  hn/.style={inner sep=0pt,anchor=north,font=\fontsize{15}{16}\selectfont,text=acdark},
  ln/.style={font=\bfseries\fontsize{@F19}{@F19}\selectfont,text=inktrk!55!white,inner sep=0pt,anchor=base west}]"""]
    o[0]=o[0].replace('@SX',str(sx)).replace('@SY',str(sy))
    for n in (28,17,19): o[0]=o[0].replace('@F%d'%n,'%.1f'%(n*fs))
    H=lambda x,y,s: o.append(r"\node[hn] at (%.2f,%.2f) {\scalebox{%.2f}{%s}};"%(x,y,1.15*fs,s))
    # ---- lane 1: on foot ----
    b=6.0
    o.append(r"\draw[gr] (0,%.2f)--(13.9,%.2f);"%(b,b))
    o.append(r"\draw[pth] (0.3,%.2f)--(2.3,%.2f);"%(b+0.14,b+0.14))
    o.append(r"\draw[pth,dash pattern=on 9pt off 9pt] (2.3,%.2f)--(4.2,%.2f);"%(b+0.14,b+0.14))
    o.append(r"\draw[pth] (4.2,%.2f) .. controls (4.8,%.2f) and (5.6,%.2f) .. (6.3,%.2f);"%(b+0.14,b+1.95,b+1.95,b+1.3))
    o.append(r"\fill[inktrk!10!white,draw=inktrk!45!white,line width=2pt,rounded corners=3pt] (6.3,%.2f) rectangle (8.7,%.2f);"%(b+0.75,b+1.85))
    for yy in (1.12,1.48): o.append(r"\draw[inktrk!30!white,line width=1.2pt] (6.3,%.2f)--(8.7,%.2f);"%(b+yy,b+yy))
    o.append(r"\draw[pth] (6.3,%.2f)--(8.7,%.2f);"%(b+1.3,b+1.3))
    o.append(r"\draw[pth] (8.7,%.2f) .. controls (9.1,%.2f) and (9.8,%.2f) .. (10.4,%.2f);"%(b+1.3,b+2.1,b+2.2,b+1.75))
    o.append(r"\draw[pth,-{Triangle[length=20pt,width=20pt]}] (10.4,%.2f) to[out=-35,in=180] (11.3,%.2f) arc (-90:270:0.42) to[out=0,in=110] (13.3,%.2f);"%(b+1.75,b+0.78,b+0.16))
    for x,y,n in [(1.25,0.62,'run'),(3.25,0.62,'slide'),(5.0,1.9,'jump'),(7.5,2.05,'wall run'),(9.6,2.4,'wall kick'),(11.3,1.9,'flip'),(13.0,0.95,'land')]:
        o.append(r"\node[nm] at (%.2f,%.2f) {%s};"%(x,b+y,n))
    o.append(r"\node[sb] at (12.55,%.2f) {front, back, side};"%(b+1.5))
    H(1.25,b-0.22,r"6.5 m/s")
    H(3.25,b-0.22,r"tap \K{shift} \PB")
    H(5.0,b-0.22,r"\K[cjump]{space} \PA")
    H(7.5,b-0.22,r"hold \K[cmove]{w} \PG{LS}")
    H(9.3,b-0.22,r"\K[cjump]{space} \PA")
    H(11.9,b-0.22,r"hold \K{c}+\K[cmove]{w}\K[cmove]{a}\K[cmove]{s}\K[cmove]{d}\ \PB+\PG{LS}")
    # ---- lane 2: trampoline and wings ----
    b=3.3
    o.append(r"\draw[gr] (0,%.2f)--(13.9,%.2f);"%(b,b))
    o.append(r"\node[ln] at (0,%.2f) {TRAMPOLINE};"%(b+1.55))
    o.append(r"\node[ln] at (10.3,%.2f) {WINGS};"%(b+1.55))
    o.append(r"\draw[acdark,line width=3pt] (0.85,%.2f)--(0.85,%.2f) (2.75,%.2f)--(2.75,%.2f);"%(b,b+0.5,b,b+0.5))
    o.append(r"\draw[cuse,line width=7pt] (0.65,%.2f) .. controls (1.4,%.2f) and (2.2,%.2f) .. (2.95,%.2f);"%(b+0.52,b+0.36,b+0.36,b+0.52))
    o.append(r"\draw[pth] (1.8,%.2f) .. controls (1.95,%.2f) and (2.7,%.2f) .. (3.3,%.2f) to[out=-35,in=180] (4.3,%.2f) arc (-90:270:0.36) to[out=0,in=180] (5.9,%.2f) -- (7.4,%.2f);"%(b+0.46,b+1.55,b+1.65,b+1.25,b+0.62,b+1.0,b+1.0))
    o.append(r"\draw[pth,-{Triangle[length=20pt,width=20pt]}] (7.4,%.2f) to[out=25,in=205] (8.3,%.2f) to[out=25,in=170] (9.3,%.2f) to[out=-10,in=165] (13.3,%.2f);"%(b+1.0,b+1.2,b+1.25,b+0.16))
    for x in (5.9,7.4): o.append(r"\fill[white,draw=inktrk,line width=4pt] (%.2f,%.2f) circle (@R13);"%(x,b+1.0))
    for x,y,n in [(0.95,0.95,'bounce'),(4.3,1.5,'again'),(5.9,1.3,'tuck'),(7.4,1.3,'layout'),(9.0,1.5,'flap'),(11.6,0.95,'glide')]:
        o.append(r"\node[nm] at (%.2f,%.2f) {%s};"%(x,b+y,n))
    H(1.8,b-0.22,r"hold \K[cjump]{space} \PA")
    H(4.0,b-0.22,r"keep both held")
    H(5.75,b-0.22,r"hold \K{c} \PB")
    H(7.55,b-0.22,r"double-tap \K{c} \PB")
    H(9.3,b-0.22,r"\K[cjump]{space} \PA")
    H(11.6,b-0.22,r"hold")
    if not wheels:
        o.append(r"\end{tikzpicture}")
        r='\n'.join(o)
        for k,v in (('@R07',0.07),('@R30',0.3),('@R28',0.28),('@R13',0.13)): r=r.replace(k,'%.3fin'%(v*fs))
        return r
    # ---- lane 3: on wheels ----
    b=0.75
    o.append(r"\fill[inktrk!10!white] (0.2,%.2f) -- (0.2,%.2f) .. controls (0.5,%.2f) and (0.9,%.2f) .. (1.6,%.2f) -- (3.2,%.2f) .. controls (3.9,%.2f) and (4.3,%.2f) .. (4.6,%.2f) -- (4.6,%.2f) -- cycle;"%(b-0.05,b+1.25,b+0.4,b,b,b,b,b+0.4,b+1.25,b-0.05))
    o.append(r"\draw[gr] (0.2,%.2f) .. controls (0.5,%.2f) and (0.9,%.2f) .. (1.6,%.2f) -- (3.2,%.2f) .. controls (3.9,%.2f) and (4.3,%.2f) .. (4.6,%.2f);"%(b+1.25,b+0.4,b,b,b,b,b+0.4,b+1.25))
    o.append(r"\draw[acdark,line width=5pt] (2.0,%.2f)--(2.8,%.2f); \fill[acdark] (2.15,%.2f) circle (@R07) (2.65,%.2f) circle (@R07);"%(b+0.24,b+0.24,b+0.11,b+0.11))
    o.append(r"\fill[inktrk!10!white] (5.6,%.2f) -- (5.6,%.2f) -- (7.0,%.2f) .. controls (7.9,%.2f) and (8.4,%.2f) .. (8.8,%.2f) -- (8.8,%.2f) -- cycle;"%(b-0.05,b,b,b,b+0.4,b+1.25,b-0.05))
    o.append(r"\draw[gr] (5.6,%.2f) -- (7.0,%.2f) .. controls (7.9,%.2f) and (8.4,%.2f) .. (8.8,%.2f);"%(b,b,b,b+0.4,b+1.25))
    o.append(r"\draw[acdark,line width=5pt] (6.7,%.2f) circle (@R30); \fill[acdark] (6.7,%.2f) circle (@R07);"%(b+0.34,b+0.34))
    o.append(r"\draw[gr] (9.8,%.2f)--(13.9,%.2f);"%(b,b))
    o.append(r"\draw[acdark,line width=4.5pt] (11.2,%.2f) circle (@R28) (12.4,%.2f) circle (@R28); \draw[acdark,line width=4.5pt] (11.2,%.2f)--(11.65,%.2f)--(12.15,%.2f)--(12.4,%.2f) (11.65,%.2f)--(11.9,%.2f)--(12.15,%.2f) (11.55,%.2f)--(11.8,%.2f);"%(b+0.32,b+0.32,b+0.32,b+0.85,b+0.85,b+0.32,b+0.85,b+0.32,b+0.85,b+0.98,b+0.98))
    for x,n in [(2.4,'skateboard'),(7.2,'monowheel'),(11.8,'bike')]:
        o.append(r"\node[nm] at (%.2f,%.2f) {%s};"%(x,b+1.25,n))
    for x,s in [(2.4,r"ollie\ms kickflip\ms heelflip\ms shove-it\ms bowl lock"),(7.2,r"pump\ms turbo"),(11.8,r"side dash\ms 180\ms 360")]:
        o.append(r"\node[sb,anchor=north] at (%.2f,%.2f) {%s};"%(x,b-0.2,s))
    o.append(r"\end{tikzpicture}")
    r='\n'.join(o)
    for k,v in (('@R07',0.07),('@R30',0.3),('@R28',0.28),('@R13',0.13)): r=r.replace(k,'%.3fin'%(v*fs))
    return r

def blk(w,x,y,body): return "\\begin{blk}{%sin}{%sin}{%sin}\n%s\n\\end{blk}\n"%(w,x,y,body)

PAGE=r"\begin{tikzpicture}[remember picture,overlay,x=1in,y=-1in,shift={(current page.north west)}]"
def ground(title,tiles,extra=''):
    o=[PAGE,head.replace('{inputs and outputs}','{'+title+'}')]
    for (x0,y0,x1,y1,tint,ink,name) in tiles:
        o.append(r"  \fill[%s,rounded corners=18pt] (%s,%s) rectangle (%s,%s);"%(tint,x0,y0,x1,y1))
        if name: o.append(r"  \node[anchor=base west,inner sep=0pt,text=%s,font=\fsect] at (%s,%s) {%s};"%(ink,x0+0.4,y0+1.05,name))
    o.append(extra); o.append(r"\end{tikzpicture}")
    return '\n'.join(o)
def parts(card):
    m=re.match(r"\\card\{(\w+)\}\{(\\icon\{.*\})\}\{([^{}]+)\}\n(.*)",card,re.S)
    return m.group(2),m.group(3),m.group(4).strip()
def rowsof(rs,fs=34,gap=0.12,ink='inkin'):
    o=[]
    for a,b in rs:
        o.append(r"{\fontsize{%d}{%d}\selectfont{\bfseries\color{%s!85!black}%s}\par\vspace{0.03in}\fontsize{%d}{%d}\selectfont\color{acdark}%s\par}\vspace{%sin}"%(fs,fs+4,ink,a,int(fs*0.78),int(fs*0.78)+7,b,gap))
    return '\\raggedright\n'+'\n'.join(o)
ic=lambda k,sc: r"\scalebox{%s}{%s}"%(sc,parts(inp[k])[0])
HOLD=r"{\fontsize{30}{46}\selectfont\color{acdark}\raggedright hold\par \PX{} drop\par \PY{} drone\par \PB{} remove\par \PG{START} prompt\par}"

# ---------------- page 1: controls ----------------
TX=[14.7,19.99,25.28,30.57]; TW=4.98
p1=[ground('controls',[(0.45,3.4,35.55,15.6,'tintin','inkin','KEYS'),(0.45,15.9,14.4,23.55,'tintin','inkin','PAD')]+
     [(x,15.9,x+TW,23.55,'tintin','inkin',n) for x,n in zip(TX,['GLASS','HEADSET','VOICE','AGENT'])],
     r"  \node[anchor=base east,inner sep=0pt,text=acdark,font=\fontsize{36}{36}\selectfont] at (35.1,4.45) {mouse: \textcolor{clook!80!black}{\bfseries look}\quad left: \textcolor{cuse!80!black}{\bfseries use, fire}\quad right, wheel: \textcolor{clook!80!black}{\bfseries zoom}};"),
 blk(34.0,0.9,4.75,kb),
 blk(10.6,3.6,16.1,"\\raggedleft\\scalebox{1.6}{"+pad+"}"),
 blk(2.6,0.85,17.6,HOLD),
 blk(4.3,TX[0]+0.4,17.4,rowsof([('tap','walk'),('hold','run'),('drag','look'),('pinch','camera'),('third finger','use')])),
 blk(4.3,TX[1]+0.4,17.4,rowsof([('left stick','walk'),('right stick','turn 30°'),('pinch','walk, bare hands'),('VR and AR','')])),
 blk(4.3,TX[2]+0.4,17.4,rowsof([(r'hold \scalebox{1.6}{\K{m}}','speak'),('captions','your words, on screen'),('@jeffrey only','for now')])+"\n\\vspace{0.35in}\\par "+ic('Microphone',3.4)),
 blk(4.3,TX[3]+0.4,17.4,rowsof([('walk',''),('look',''),('use',''),('talk','')],gap=0.0)+"\n\\vspace{0.2in}{\\fontsize{26}{33}\\selectfont\\color{acdark}ask an agent to do it for you\\par}\\vspace{0.35in}"+ic('Agents',3.4)),
 "\\clearpage\n"]

# ---------------- page 2: tricks ----------------
def veh(img,w,rs):
    return (r"\begin{minipage}[t]{%sin}\vspace{0pt}\includegraphics[width=%sin]{figures/%s}\end{minipage}"%(w,w,img)), rs
def trow(n,k): return r"{\fontsize{38}{42}\selectfont{\bfseries\color{inktrk!85!black}%s}\quad\raisebox{-0.07in}{\scalebox{2.3}{\fontsize{15}{16}\selectfont\color{acdark}%s}}\par}\vspace{0.17in}"%(n,k)
def tlist(rs): return '\\raggedright\n'+'\n'.join(trow(a,b) for a,b in rs)
VX=[0.45,12.25,24.05]; VW=11.5
sk=[('ollie',r"\K[cjump]{space} \PA"),('kickflip',r"\K[cmove]{a} \PG{LS} left"),('heelflip',r"\K[cmove]{d} \PG{LS} right"),('shove-it',r"\K[cmove]{s} \PG{LS} back"),('360 flip',r"\K[cmove]{w} \PG{LS} forward"),('bowl lock',r"\K[cjump]{space} \PA{} breaks free")]
mo=[('pump',r"hold \K{shift} \PB{} through a bank"),('turbo',r"keep your speed"),('pipe exit',r"\K{shift} \PB{} in the air")]
bi=[('lift',r"\K[cjump]{space} \PA"),('lower',r"\K{shift} \PB"),('side dash',r"\K[cmove]{a}\K[cmove]{a} \PG{LS} twice"),('180',r"\K[cmove]{a}\K[cmove]{d}\K[cmove]{a} \PG{LS} left, right, left"),('360',r"hold the last")]
ride=r"{\fontsize{28}{32}\selectfont\color{acdark}get on: \scalebox{1.9}{\fontsize{15}{16}\selectfont\K[cbike]{b} \PY}\par}"
p2=[ground('tricks',[(0.45,3.4,35.55,15.3,'tinttrk','inktrk','ON FOOT')]+[(x,15.6,x+VW,23.55,'tinttrk','inktrk',n) for x,n in zip(VX,['SKATEBOARD','MONOWHEEL','BIKE'])],
     '\n'.join(r"  \node[anchor=%s east,inner sep=0pt] at (%s,%s) {\includegraphics[width=%sin]{figures/obj-%s.png}};"%(a,x+VW-0.35,y,w,c) for a,x,y,w,c in (('north',VX[0],16.15,4.0,'mq3'),('south',VX[1],23.1,6.2,'6oj'),('north',VX[2],16.1,2.7,'te7')))),
 blk(34.0,1.0,4.3,course(2.42,1.7,1.85,wheels=False)),
 blk(8.6,VX[0]+0.4,17.25,ride+"\\vspace{0.2in}\n"+tlist(sk)),
 blk(10.6,VX[1]+0.4,17.25,ride+"\\vspace{0.2in}\n"+tlist(mo)),
 blk(10.6,VX[2]+0.4,17.25,ride+"\\vspace{0.2in}\n"+tlist(bi)),
 "\\clearpage\n"]

# ---------------- page 3: capabilities ----------------
def cap(k,src,sc=3.5,fs=54,ts=33):
    i_,n_,x_=parts(src[k]) if isinstance(src,dict) else parts(src)
    return r"{\scalebox{%s}{%s}\par\vspace{0.12in}\fontsize{%d}{%d}\selectfont\bfseries\raggedright %s\par}\vspace{0.06in}{\fontsize{%d}{%d}\selectfont\color{acdark}\raggedright %s\par}"%(sc,i_,fs,fs+4,n_,ts,ts+8,x_)
insk=['Keys and mouse','Glass','Headset and hands','Microphone','Agents']
IW=6.66; IX=[0.85+i*(IW+0.25) for i in range(5)]
OX=[0.85,9.55,18.25]
p3=[ground('capabilities',[(0.45,3.4,35.55,10.3,'tintin','inkin','IN'),(0.45,10.6,35.55,23.55,'tintout','inkout','OUT')],
     r"""  \begin{scope}[blend mode=multiply]
    \node[anchor=south east,inner sep=0pt] at (35.35,23.4) {\includegraphics[width=8.6in]{figures/out-body.png}};
  \end{scope}""")]+\
 [blk(6.2,x,5.0,"\\color{inkin}"+cap(k,inp)) for x,k in zip(IX,insk)]+\
 [blk(8.0,OX[i%3],12.1+(i//3)*5.3,"\\color{inkout}"+cap(None,outp[i])) for i in range(6)]+\
 [blk(8.0,27.0,12.1,"\\color{inkout}"+cap(None,outp[6])),
 "\\end{document}\n"]

# ---------------- illustrated sheets: each module is one 3:2 illy drawing ----------------
def tiles32(title,top,bottom):
    o=[]
    for i,n in enumerate(top):
        x=0.45+i*17.7; o.append((x,3.4,x+17.4,15.0,n))
    for i,n in enumerate(bottom):
        x=0.45+i*11.8; o.append((x,15.3,x+11.5,22.97,n))
    e='\n'.join(r"  \begin{scope}\clip[rounded corners=18pt] (%s,%s) rectangle (%s,%s); \node[anchor=north west,inner sep=0pt] at (%s,%s) {\includegraphics[width=%sin,height=%sin]{figures/illy-%s.jpg}};\end{scope}"%(x0,y0,x1,y1,x0,y0,x1-x0,y1-y0,n) for x0,y0,x1,y1,n in o)
    return ground(title,[],e)
illy=[tiles32('controls',['keys-left','keys-right'],['pad','glass','headset']),"\\clearpage\n",tiles32('tricks',['onfoot','air'],['skateboard','monowheel','bike']),"\\clearpage\n",tiles32('capabilities',['screen','sound'],['voice','tapes','lookon']),"\\end{document}\n"]
body=p1+p2+p3
if __name__=='__main__':
    open(D+'rax-io.tex','w').write(pre+'\n'.join(body))
    open(D+'rax-io-illy.tex','w').write(pre+'\n'.join(illy))
    print('ok')
