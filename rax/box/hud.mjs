// RAX draws the entire control surface with its own glyphs in the HUD pass.
// Keep pointer picking in the same coordinates, including reduced densities.
import { model } from '../paint.mjs';
import { poolInk, secondsLeft } from '../bowl-wash.mjs';
import { FULL_AT, DRAIN_AT, WASH_END, SEA_PERIOD } from '../bowl-ship.mjs';
import { clamp, duration } from './space.mjs';

const black=0x141225, bg=0x222039, raised=0x393657, white=0xfff9ec, gray=0xb1aacb;
const pink=0xff8fc6, gold=0xffd57b, mint=0x6df5c2, blue=0x81ceff;
export const scenes=['goo','model','blocks','pool','input'];
const labels=['goo','hermit','blocks','pool','file'];
const colors=[pink,gold,white,blue,mint];

export class BoxHud {
  pick(x,y) {
    return this.hits?.findLast(b=>x>=b.x && y>=b.y && x<b.x+b.w && y<b.y+b.h);
  }
  point(event) {
    const r=event.currentTarget.getBoundingClientRect();
    return [(event.clientX-r.left)*this.w/r.width,(event.clientY-r.top)*this.h/r.height];
  }
  lineAt(x,y) {
    const {lines,row,col,left,top}=this.editor;
    const i=clamp(row+Math.floor((y-top)/11),0,lines.length-1);
    return lines.slice(0,i).reduce((sum,line)=>sum+line.length+1,0)+
      clamp(col+Math.round((x-left)/6),0,lines[i].length);
  }
  draw(p,width,height,s) {
    const scale=Math.min(width/270,height/178,Math.max(1.5,Math.round(Math.min(width/490,height/325))));
    const w=this.w=Math.round(width/scale), h=this.h=Math.round(height/scale);
    const hits=this.hits=[], narrow=w<414, wet=s.scene==='pool', walk=s.mode==='walk';
    const gap=2, pad=6, bh=18, center=Math.floor(w/2);
    let z=.001;
    const mesh=model(({rect,text})=>{
      // Projector.overlay reverses the horizontal axis, as in view.mjs.
      const fill=(x,y,a,b,c)=>rect(w/2-x-a,h/2-y-b,z-=.000001,a,b,c);
      const word=(str,x,y,c=white)=>text(str,x-w/2+(str.length*6-1)/2,h/2-y-4,z-=.000001,1,c,true);
      const hit=(id,x,y,a,b)=>hits.push({id,x,y,w:a,h:b});
      const btn=(id,str,x,y,a,c=white,active=false)=>{
        const hover=id===s.hover;
        fill(x,y+2,a,bh,black);
        fill(x,y,a,bh,active?c:hover?raised:bg);
        if(hover && !active)fill(x,y+bh-1,a,1,c);
        word(str,x+Math.floor((a-str.length*6+1)/2),y+5,active?black:c);
        hit(id,x,y,a,bh+2);
      };
      const strip=(items,y,left=null)=>{
        const widths=items.map(([,str,,,width])=>width || str.length*6+(narrow?8:12));
        const total=widths.reduce((a,b)=>a+b+gap,0)-gap;
        let x=left??Math.floor((w-total)/2);
        items.forEach(([id,str,c,on],i)=>{
          btn(id,str,x,y,widths[i],c,on);
          x+=widths[i]+gap;
        });
      };
      const tag=(str,x,y,c=white)=>{
        fill(x,y,8+str.length*6,14,black);
        word(str,x+4,y+3,c);
      };
      if(s.hidden) {
        btn('hide','+',w-26,pad,20,white);
        return;
      }
      if(s.edit) {
        const {text:value,start,end,caret,scroll,error}=s.edit;
        const a=Math.min(322,w>430?Math.floor(w*.53):w-pad*2), x=w-pad-a;
        const cols=Math.floor((a-30)/6), rows=Math.min(32,Math.floor((h-65)/11));
        const lines=value.split('\n'), before=value.slice(0,caret).split('\n');
        const r=before.length-1, k=before.at(-1).length;
        const row=clamp(scroll??r-rows+2,0,Math.max(0,lines.length-rows)), col=Math.max(0,k-cols+2);
        const left=x+25, top=34;
        this.editor={lines,row,col,left,top,rows,cols};
        const bottom=top+rows*11;
        fill(x,pad,a,bottom+15,black);
        strip([['back','< back',pink],['undo','original'],['save','save .lisp',mint]],pad,x);
        let offset=lines.slice(0,row).reduce((sum,line)=>sum+line.length+1,0);
        for(let i=row;i<Math.min(lines.length,row+rows);i++){
          const y=top+11*(i-row), line=lines[i];
          if(i===r)fill(x+1,y-1,a-2,11,bg);
          word(String(i+1).padStart(3,' '),x+2,y,gray);
          const lo=clamp(start-offset-col,0,cols), hi=clamp(end-offset-col,0,Math.min(cols,line.length));
          if(hi>lo)fill(left+lo*6,y-1,(hi-lo)*6,10,0x52426f);
          word(line.slice(col,col+cols),left,y,line.trim().startsWith(';')?mint:white);
          if(i===r)fill(left+(k-col)*6-1,y-1,1,10,gold);
          offset+=line.length+1;
        }
        hit('source',x,top-3,a,rows*11+3);
        word((error || 'KidLisp  '+value.length+' / 8000').slice(0,cols+3),x+4,bottom+5,error?pink:gray);
        return;
      }
      if(s.bench) {
        const pct=clamp(s.bench.age/(duration+1),0,1);
        const x=center-90,y=h-31;
        fill(x,y,120,18,black);
        fill(x,y+15,Math.round(pct*120),3,mint);
        word(s.bench.age<1?'warming up':'measuring '+Math.round(pct*100)+'%',x+5,y+4);
        btn('run','cancel',x+122,y,56,pink);
        return;
      }
      const modes=[['studio','studio'],['walk','walk'],['bench','bench']];
      strip(modes.map(([id,label])=>[id,label,mint,id===s.mode]),pad,narrow?pad:null);
      if(!narrow) {
        btn('reset','raxbox',pad,pad,54,pink);
        const count=s.fields?s.fields+' fields':s.tris+' tris';
        tag(s.model.slice(0,Math.min(18,Math.floor((w-175)/12))),pad,pad+23);
        if(w>=520)tag(count,pad,pad+38,gray);
        if(w>=565)tag(s.backend+(s.fps?' '+s.fps+' fps':''),w-211,pad+2,gray);
      }
      btn('tools','tools',w-75,pad,43,gold,s.tools);
      btn('hide','-',w-29,pad,23);
      if(s.tools) {
        const items=[
          ...wet?[]:[['edit','edit KidLisp',mint],['finish','finish  '+(s.material||'source')],['light','lamp  '+s.light.toFixed(1)+' m'],['walls','walls  '+(s.neutral?'gray':'Cornell')],['grid','grid  '+(s.grid?'on':'off')]],
          ...!wet && s.backend==='WebGPU'?[['fields','smooth goo  '+(s.smooth?'on':'off')]]:[],
          ['wire','wire  '+(s.wire?'on':'off')],['density','scale  '+s.density+'x'],
          ['reset','reset view',pink],['open','open .lisp',blue],['snap','save PNG',gold]];
        const n=Math.min(items.length,Math.floor((h-40)/21));
        for(let i=0;i<items.length;i++){
          const [id,str,c]=items[i];
          btn(id,str,w-pad-134-Math.floor(i/n)*136,31+21*(i%n),134,c);
        }
        return;
      }
      const y=h-pad-20, mid=y-23, top=mid-23;
      const slots=scenes.slice(0,s.input?5:4);
      const a=Math.floor(Math.min(w-pad*2,342)/slots.length)-gap;
      strip(slots.map((id,i)=>[id,(narrow && s.input?'':(i+1)+' ')+labels[i],colors[i],id===s.scene,a]),y);
      if(walk) {
        fill(center-2,Math.floor(h/2),5,1,white);
        fill(center,Math.floor(h/2)-2,1,5,white);
        strip([['drop','drop ball',gold],['clear','clear'],['jump','jump',mint]],mid);
        if(s.touch) {
          for(const [name,dx,dy] of [['W',1,0],['A',0,1],['S',1,1],['D',2,1]])
            btn('Key'+name,name,6+dx*26,top-22+dy*22,24);
        } else if(!narrow) tag('wasd  look: drag  jump: space',center-91,top+4);
      } else {
        const span=Math.min(340,w-14), x=Math.floor((w-span)/2);
        btn('play',s.running?'pause':'play',x,mid,44,white);
        const left=x+46, width=span-46;
        fill(left,mid,width,18,black);
        const ruler=width-44;
        fill(left+4,mid+8,ruler,2,raised);
        const pos=Math.round(ruler*s.time/(wet?SEA_PERIOD:duration));
        fill(left+4,mid+8,pos,2,gold);
        fill(left+3+pos,mid+5,3,8,white);
        word(s.time.toFixed(1)+'s',left+width-36,mid+5,gold);
        hit('seek',left+4,mid,ruler,18);
        if(s.mode==='bench') {
          strip([['run','run benchmark',mint],...s.report?[['report','save JSON',blue]]:[]],top);
          if(s.report) {
            const label=s.report.fps.toFixed(1)+' fps  '+s.report.mean.toFixed(1)+' ms  p95 '+s.report.p95.toFixed(1);
            tag(label,center-3*label.length-4,top-18,mint);
          }
        } else if(wet) {
          const [name,ink]=poolInk(s.cycle);
          const label=s.time<FULL_AT?'filling':s.time<DRAIN_AT?'drain in '+secondsLeft(s.time)+'s':s.time<WASH_END?'draining':'dry';
          tag(label,center-3*label.length-4,top-17);
          strip([['ink',name,ink],['pour','spout',blue],['dip','dip',pink],['drain','drain',gold],['sound',s.sound?'mute':'sound',mint,s.sound]],top);
        } else strip([['spin','turn',mint,s.spin],['edit','edit KidLisp',pink],['reset','reset'],['snap','PNG',gold]],top);
      }
      if(s.note)tag(s.note.slice(0,Math.floor((w-22)/6)),pad,Math.round(h*.25),gold);
    });
    p.under=1;
    p.overlay(mesh,w,h);
    p.under=0;
  }
}
