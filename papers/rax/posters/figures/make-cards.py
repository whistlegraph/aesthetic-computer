import re,sys
import os
D=os.path.dirname(os.path.dirname(os.path.abspath(__file__)))+'/'
s=open(D+'figures/rax-io-v1.tex').read()
pre=s[s.index('% === FONTS'):s.index('\\setlength{\\parindent}{0pt}')]
pre=re.sub(r"% A block of flowing content.*?\\usepackage\{hyperref\}",r"\\usepackage{hyperref}",pre,flags=re.S)
def between(a,b,start=0):
    i=s.index(a,start); j=s.index(b,i); return s[i:j]
IN=between('\\begin{blk}{5.86in}{0.78in}{4.62in}','\\end{blk}')
pieces=['\\card{'+p for p in IN.split('\\card{')[1:]]
name=lambda p: re.search(r"\}\{([^{}]+)\}\n",p).group(1)
inp={name(p):p for p in pieces}
o0=s.index('\\begin{blk}{5.86in}{29.38in}{4.62in}'); OUT=s[o0:s.index('\\end{blk}',o0)]
outp=['\\card{'+p for p in OUT.split('\\card{')[1:]]
ctl=between('\\acth{action} & \\acth{keys and mouse}','\\end{actable}')
rows=[r.strip() for r in ctl.split('\\\\ \\hline')]
head,rows=rows[0],rows[1:]
wh=between('\\acth{on wheels} & \\acth{keys}','\\end{actable}')
wrows=[r.strip() for r in wh.split('\\\\ \\hline')]
cmd=between('\\wlabel{client to server}','\\end{minipage}')
snap=between('\\wlabel{server to client}','\\end{code}')+'\\end{code}'
http=between('\\wlabel{HTTP, under','\\end{minipage}')
import importlib,os
sys_path=__import__('sys').path; sys_path.insert(0,os.path.dirname(os.path.abspath(__file__)))
mp=importlib.import_module('make-poster')
def table(hd,rs,w='5.95in',c1='1.2in'):
    return ("\\begin{minipage}{%s}\\color{thtext}\\ftab\\colorlet{actablerule}{panelrule!55!white}\\colorlet{actablehead}{panel}\n"
    "\\begin{actable}[colback=panel,colframe=panel,arc=9pt,fontupper=\\ftab\\color{thtext},boxrule=1pt,left=0pt,right=0pt,top=0pt,bottom=0pt,before skip=0pt]{@{\\hspace{7pt}}>{\\bfseries\\raggedright\\arraybackslash}p{%s}>{\\raggedright\\arraybackslash}X>{\\raggedright\\arraybackslash}X}\n"%(w,c1)
    + hd+' \\\\ \\hline\n'+' \\\\ \\hline\n'.join(rs)+'\n\\end{actable}\\end{minipage}')
import sys
SAFE='--safe' in sys.argv
on=lambda o: r"\newline{\fontsize{11}{13}\selectfont\mdseries\color{thdim}\parbox[t]{\linewidth}{\raggedright "+o+"}}"
foot=[
 r"slide & from a run, tap \K{shift} & tap \PB",
 r"jump & \K[cjump]{space} & \PA",
 r"wall run"+on("a wall")+r" & in a jump, hold \K[cmove]{w} & hold \PG{LS}",
 r"wall kick"+on("a wall")+r" & \K[cjump]{space} & \PA",
 r"bounce"+on("trampoline")+r" & hold \K[cjump]{space} through the mat & hold \PA",
 r"frontflip, backflip, sideflip"+on("any air")+r" & hold \K{c} + \K[cmove]{w}\K[cmove]{a}\K[cmove]{s}\K[cmove]{d} & hold \PB{} + \PG{LS}",
 r"again & keep both held & keep both held",
 r"tuck & hold \K{c}, no direction & hold \PB",
 r"layout & double-tap \K{c} & double-tap \PB",
 r"flap, glide"+on("wings")+r" & in the air \K[cjump]{space}\ms hold & \PA\ms hold",
]
cd=lambda c: r"{\ttfamily\color{thkey}"+c+"}"
objs=[
 r"wings"+on(r"no \$code yet")+r" & walk over the bag & in the air \K[cjump]{space} \PA: flap\ms hold: glide",
 r"trampoline & northeast of centre & hold \K[cjump]{space} \PA{} through the mat\ms flips",
 r"monowheel"+on(cd(r"\$6oj"))+r" & beside it \K[cbike]{b} \PY & pump banks\ms turbo\ms pipe airs",
 r"skateboard"+on(cd(r"\$mq3"))+r" & beside it \K[cbike]{b} \PY & ollie\ms flips\ms bowl lock",
 r"bike"+on(cd(r"\$te7"))+r" & beside it \K[cbike]{b} \PY & \K[cjump]{space} \PA{} lifts\ms \K{shift} \PB{} lowers\ms side dash\ms 180, 360",
 r"chalk"+on(cd(r"\$vwh")+", seven colours")+r" & walk over it, or \K[cuse]{e} \PG{RT} & hold \K{c} + left mouse, or \PG{RT} + \PG{RS}: draw\ms CLEAN pad: jump on it to wipe",
 r"guns"+on("pistol "+cd(r"\$m6e")+r"\\ SMG "+cd(r"\$754")+r"\\ shotgun "+cd(r"\$wvj")+r"\\ railgun "+cd(r"\$867"))+r" & at the rack, click or \PG{RT} & \K[cuse]{f} \PG{RT} fire\ms \K[clook]{z} \PG{LT} zoom\ms hold \K[cdrop]{x} \PX{} drop",
 r"nades"+on("smoke, flash")+r" & the table by the rack, \PG{RT} & pull, then throw",
 r"balloon string & jump beside it & forward: climb\ms back: slide\ms jump at the knot: onto the crown",
 r"radio & from a drone \K[cuse]{f} \PX & \PG{D\du} \PG{D\dd} station\ms \PA{} tune",
 r"tower screen & aim at a row & \K[cuse]{e} \PG{RT}: the room's arrangement",
 r"Notepat"+on("plaza")+r" & aim at it & \K[cuse]{f}: play the keys",
]
strip=lambda piece,nm: piece[piece.index('{'+nm+'}\n')+len(nm)+3:]
cards=[]
def card(tint,ink,title,body,anchor='north'):
    cards.append((tint,ink,title,body,anchor))
def W(body,w='5.86in',gap='30pt'):
    return "\\begin{minipage}{%s}\\fontsize{21.5}{28}\\selectfont\\raggedright\\color{acdark}\\setlength{\\cardgap}{%s}\n%s\n\\end{minipage}"%(w,gap,body)
card('tintin','inkin','in',W('\n'.join(inp[k] for k in ['Keys and mouse','Glass','Headset and hands','Microphone']) + '\n' + mp.inp['Agents'],gap='22pt'))
card('tintin','inkin','keys',mp.keyboard(-1,7.55,20,36,3))
card('tintin','inkin','keys',mp.keyboard(7.55,99,20,36))
card('tintin','inkin','pad',W(strip(inp['Standard pad'],'Standard pad'),'5.86in'),'center')
for k in range(3):
    card('tintctl','inkctl','controls',table(head,rows[k*8:k*8+8],'4.9in','1.05in'))
card('tinttrk','inktrk','tricks',table(r"\acth{on foot} & \acth{keys} & \acth{pad}",foot,'5.2in','1.5in'))
card('tinttrk','inktrk','tricks',table(wrows[0],wrows[1:],'5.9in','1.5in'))
OH=r"\acth{object} & \acth{get it} & \acth{it does}"
card('tintctl','inkctl','objects',table(OH,objs[:6],'5.7in','1.25in'))
card('tintctl','inkctl','objects',table(OH,objs[6:],'5.7in','1.25in'))
card('tintout','inkout','out',W('\n'.join(outp[:4]),'5.5in','34pt'))
card('tintout','inkout','out',W('\n'.join(outp[4:]),'5.5in','34pt'))
N=len(cards)+1
safe=r"\draw[acpink,dash pattern=on 3pt off 2pt,line width=0.5pt] (0.3,0.3) rectangle (3.7,5.7); \node[anchor=south west,inner sep=1pt,text=acpink,font=\fontsize{5}{5}\selectfont] at (0.3,0.3) {safe 0.3 in};" if SAFE else ""
doc=["% !TEX program = xelatex","% Rax inputs and outputs, as cards (4 x 6 in). Generated from figures/rax-io-v1.tex by figures/make-cards.py; the bindings are the poster's.",
"\\documentclass[10pt]{article}","\\usepackage[paperwidth=4in,paperheight=6in,margin=0in]{geometry}",pre,
r"""\usepackage{adjustbox}
\setlength{\parindent}{0pt}\pagestyle{empty}
\definecolor{cardedge}{RGB}{190,180,205}
\newsavebox{\cbox}
\renewcommand{\ms}{\textcolor{thdim}{\,·\,}\allowbreak}
% Safe zone: 0.3 in inside the trim on every side. Title, counter, body and foot all sit inside it.
\newcommand{\cardpage}[6]{% tint, ink, title, number, body, anchor
\null
\begin{tikzpicture}[remember picture,overlay,x=1in,y=-1in,shift={(current page.north west)}]
  \fill[#1,draw=cardedge,line width=0.8pt,rounded corners=11pt] (0.1,0.1) rectangle (3.9,5.9);
  \node[anchor=base west,inner sep=0pt,text=#2,font=\acbold\fontsize{30}{30}\selectfont] at (0.38,0.72) {#3{\color{acpink}.}};
  \node[anchor=base east,inner sep=0pt,text=thdim,font=\ttfamily\fontsize{7}{7}\selectfont] at (3.62,0.46) {#4};
  \ifx#6c\node[anchor=center,inner sep=0pt] at (2,3.25) {#5};\else\node[anchor=north,inner sep=0pt] at (2,1.02) {#5};\fi
  \node[anchor=base west,inner sep=0pt,text=thdim,font=\fontsize{6.5}{7}\selectfont] at (0.38,5.6) {raX.ac inputs and outputs};
  @@SAFE@@
\end{tikzpicture}\clearpage}
\begin{document}
\pagecolor{paper}
\null
\begin{tikzpicture}[remember picture,overlay,x=1in,y=-1in,shift={(current page.north west)}]
  \fill[tinthead,draw=cardedge,line width=0.8pt,rounded corners=11pt] (0.1,0.1) rectangle (3.9,5.9);
  \node[anchor=base east,inner sep=0pt,text=thdim,font=\ttfamily\fontsize{7}{7}\selectfont] at (3.62,0.46) {01 / @@N@@};
  \begin{scope}[shift={(0.38,0.66)},x=0.0752in,y=0.0752in]\raxmarkpixels\end{scope}
  \node[anchor=base west,inner sep=0pt,text=acdark,font=\acbold\fontsize{34}{36}\selectfont] at (0.38,2.05) {inputs};
  \node[anchor=base west,inner sep=0pt,text=acdark,font=\acbold\fontsize{34}{36}\selectfont] at (0.38,2.57) {and outputs{\color{acpink}.}};
  \begin{scope}[blend mode=multiply]\node[anchor=south,inner sep=0pt] at (2,5.36) {\includegraphics[width=3.0in]{figures/out-body.png}};\end{scope}
  \node[anchor=base west,inner sep=0pt,text=thdim,font=\fontsize{8}{8}\selectfont] at (0.38,5.6) {by {\bfseries\color{achandle}@jeffrey}\quad \textcolor{thtext}{Aesthetic}{\color{acpink}.}\textcolor{thtext}{Computer}\quad december 2026};
  @@SAFE@@
\end{tikzpicture}\clearpage
""".replace("@@N@@","%02d"%N).replace("@@SAFE@@",safe)]
for i,(tint,ink,title,body,anchor) in enumerate(cards):
    doc.append("\\begin{lrbox}{\\cbox}%s\\end{lrbox}\n\\cardpage{%s}{%s}{%s}{%02d / %02d}{\\adjustbox{width=3.24in,max totalheight=%s}{\\usebox{\\cbox}}}{%s}\n"%(body,tint,ink,title,i+2,N,'4.36in',anchor[0]))
doc.append("\\end{document}\n")
out='\n'.join(doc).replace('\\input{figures/rax-mark.tex}','\\input{../posters/figures/rax-mark.tex}').replace('\\graphicspath{{./}{figures/}}','\\graphicspath{{../posters/}{../posters/figures/}}')
open(D+'../cards/'+('rax-io-cards-safe.tex' if SAFE else 'rax-io-cards.tex'),'w').write(out)
print(N,'cards')
