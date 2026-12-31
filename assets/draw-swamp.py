"""Draws the tile of the swamp, a flooded forest, into tileset.png in the directory of this
file: python3 assets/draw-swamp.py. It needs numpy and Pillow.

The tile has only black and white and is endless in all directions. If the waves or trees
are moved, look after the places of the toad in +sights+ (sights.lisp): it comes up behind
the waves."""
import math, os, random
import numpy as np
from PIL import Image, ImageDraw
K=4; S=256*K; C=S//2; D=S*3//4 # the foot of things is low in their picture: trees are high
class El: # a thing with its foot at 0,0: what is black, and what is cleared behind it
    def __init__(s): s.b=Image.new('L',(S,S),0); s.c=Image.new('L',(S,S),0); s.db=ImageDraw.Draw(s.b); s.dc=ImageDraw.Draw(s.c)
    def p(s,q): return [(C+x*K,D+y*K) for x,y in q]
    def dot(s,x,y,r,ink=255,halo=0):
        for d,R,v in ((s.dc,r+halo,255),(s.db,r,ink)):
            if d is s.dc and not halo: continue
            X,Y=C+x*K,D+y*K; d.ellipse([X-R*K,Y-R*K,X+R*K,Y+R*K],fill=v)
    def stroke(s,pts,r0,r1=None,ink=255,halo=0,off=(0,0)):
        r1=r0 if r1 is None else r1; P=smooth(pts); n=len(P)
        for i,(x,y) in enumerate(P): s.dot(x+off[0],y+off[1],r0+(r1-r0)*i/max(1,n-1),ink,halo)
    def poly(s,q,ink=255,halo=False):
        s.db.polygon(s.p(q),fill=ink)
        if halo: s.dc.polygon(s.p(q),fill=255)
def smooth(p,n=14):
    if len(p)==2: 
        (a,b),(c,d)=p; m=max(2,int(math.dist(*p)*1.5)); return [(a+(c-a)*i/m,b+(d-b)*i/m) for i in range(m+1)]
    o=[]
    for i in range(len(p)-1):
        a,b,c,d=p[max(0,i-1)],p[i],p[i+1],p[min(len(p)-1,i+2)]; m=max(n,int(math.dist(b,c)*1.5))
        for j in range(m):
            u=j/m; o.append(tuple(.5*(2*b[z]+(c[z]-a[z])*u+(2*a[z]-5*b[z]+4*c[z]-d[z])*u*u+(3*b[z]-a[z]-3*c[z]+d[z])*u**3) for z in(0,1)))
    return o+[p[-1]]
class Tile:
    def __init__(s): s.a=np.zeros((S,S),bool)
    def put(s,e,x,y):
        sh=(round(y*K)-D,round(x*K)-C); s.a&=~np.roll(np.array(e.c)>127,sh,(0,1)); s.a|=np.roll(np.array(e.b)>127,sh,(0,1))
    def image(s): return Image.fromarray(np.where(s.a,0,255).astype('uint8')).resize((256,256),Image.BOX).point(lambda v:255 if v>127 else 0)
# --- things
def tree(h,seed,r=4.2,lean=0,roots=True,moss=False,ground=True):
    """A bare tree: the trunk forks, twigs at its sides, white on the left and black on the right."""
    e=El(); R=random.Random(seed); limbs=[]
    def limb(x,y,a,l,r,d):
        pts=[(x,y)]; aa=a
        for i in range(3): aa+=R.uniform(-.2,.2); x+=l/3*math.sin(aa); y-=l/3*math.cos(aa); pts.append((x,y))
        limbs.append((pts,r,max(1.1,r*(.62 if d<2 else .3)),d)); return pts,aa
    t,a=limb(0,0,lean,h*.5,r,0); x,y=t[-1]
    for z,q in((-1,R.uniform(.34,.5)),(1,R.uniform(.38,.6))): # the fork
        p,b=limb(x,y,a+z*q,h*R.uniform(.4,.5),r*.62,1); px,py=p[2]
        limb(px,py,b-z*R.uniform(.7,.9),h*.17,r*.36,2); limb(p[1][0],p[1][1],b+z*R.uniform(.5,.8),h*.17,r*.36,2)
    for z,i in((-1,1),(1,2)): px,py=t[i]; q,b=limb(px,py,a+z*R.uniform(.8,1.05),h*.24,r*.46,1); limb(q[1][0],q[1][1],b-z*.8,h*.1,r*.3,2)
    if roots:
        for z,l in((-1,1.),(1,1.15),(-.35,.6)): limbs.append(([(0,-r*1.6),(z*r*1.1,-r*.3),(z*r*2.4*l,r*.55)],r*.8,1.2,3))
    if ground: e.stroke([(-h*.17,1.5),(h*.24,1.5)],1.3); e.stroke([(r*.4,2.2),(h*.2,2.2)],2.2,.8)
    for p,a0,a1,d in limbs: e.stroke(p,a0,a1,halo=2.4)
    if r>3.4:
        for p,a0,a1,d in limbs: # the light comes from the left
            w=1.35+.2*a0
            if a0-w>.5: e.stroke(p,a0-w,max(.1,a1-w),0,off=(1.35-w,0))
        x,y=t[1]; e.stroke([(x-r*.1,y+3),(x+r*.2,y-2)],.7)
    if moss:
        for p,a0,a1,d in limbs:
            if d in(1,2):
                for x,y in (p[2:] if d==1 else p[3:]):
                    l=R.uniform(8,15)*(1.5 if h>120 else 1); e.stroke([(x,y),(x+1,y+l*.5),(x-.6,y+l)],1.2,.5)
    return e
def wave(w=34,seed=0,under=True): # like the ones of the water
    e=El(); R=random.Random(seed); k=w/36; f=R.choice([1,1,-1]); j=lambda v:v+R.uniform(-1,1)
    e.stroke([(-17*k*f,j(2.2)),(-8*k*f,j(-1.6)),(1*k*f,j(-2.4)),(9*k*f,j(.8)),(18*k*f,j(.4))],1.7,1.2,halo=1.2)
    if under: e.stroke([(-4*k,5.6),(8*k,5.6)],.75)
    return e
def rings(r,seed): # around whatever stands in the water
    e=El()
    for q,gap in((1,.5),(1.7,1.0)):
        for s0 in(0,math.pi):
            e.stroke([(q*r*math.cos(t),q*r*.3*math.sin(t)+1) for t in [s0+gap/2+(math.pi-gap)*i/8 for i in range(9)]],1.1 if q==1 else .8)
    return e
def stump(r):
    e=El(); e.poly([(-r,-r*1.3),(r,-r*1.3),(r*1.35,2),(-r*1.35,2)],halo=True); e.poly([(-r+2,-r*1.3),(r*.2,-r*1.3),(r*.3,.4),(-r*1.35+2.6,.4)],0)
    q=lambda k,ink:e.poly([(k*r*math.cos(i/16*6.283),-r*1.3+k*r*.42*math.sin(i/16*6.283)) for i in range(17)],ink,ink==255); q(1.06,255); q(.74,0); q(.42,255); q(.2,0); e.stroke([(-r*1.8,2.4),(r*2.1,2.4)],1.2); return e
def draw(t,things): 
    for e,x,y in sorted(things,key=lambda q:q[2]): t.put(e,x,y)
def flooded():
    t=Tile(); pts=[(58,98),(150,84),(212,136),(112,176),(36,222),(188,226)]
    for i,(x,y) in enumerate(pts): t.put(rings(15,i),x,y)
    ws=[]
    for row in range(8):
        for k in range(4):
            x=(k*64+row*37+(9 if row%2 else 0))%256; y=14+row*32+(k%2)*4
            if all(min(abs(x-a),256-abs(x-a))>38 or not -14<(y-b)<17 for a,b in pts): ws.append((wave(36,row*4+k),x,y))
    draw(t,ws+[(tree(88,31,4.8,.06,roots=False,ground=False),58,98),(tree(72,5,4.2,-.1,roots=False,ground=False),150,84),(tree(94,17,5,0,roots=False,ground=False),212,136),(tree(80,23,4.6,.12,roots=False,ground=False),112,176),(tree(70,28,4,-.05,roots=False,ground=False),36,222),(stump(8),188,226)]); return t
if __name__=='__main__':
    file=os.path.join(os.path.dirname(os.path.abspath(__file__)),'tileset.png')
    sheet=Image.open(file).convert('1',dither=Image.NONE)
    sheet.paste(flooded().image().convert('1',dither=Image.NONE),(8*256,0)) # the 9th of +tiles+
    sheet.save(file,optimize=True)
