"""Draws the sheets of the symbols of the tasks (symbols-*.png) into the directory of this
file: python3 assets/draw-symbols.py. It needs numpy and Pillow and some seconds.
The ship is taken from actors_sheet.png.

There is a row for each symbol with the pictures of its movement. A picture reaches from -1
to 1 in both directions; its circle is white, outside of it the sheet is transparent. The game
draws the ring in the color of the player around it."""
import math, os
from multiprocessing import Pool
import numpy as np
from PIL import Image, ImageDraw
def edt(a): # the distance of every dot to the next one that is False
    h,w=a.shape; BIG=1e4; i=np.arange(h)[:,None]
    up=np.maximum.accumulate(np.where(a,-BIG,i),0); dn=np.minimum.accumulate(np.where(a,BIG,i)[::-1],0)[::-1]
    f=(np.minimum(np.minimum(i-up,dn-i),BIG).astype('float32'))**2; j=np.arange(w,dtype='float32'); q=(j[:,None]-j[None])**2
    return np.sqrt((f[:,None,:]+q[None]).min(2))
def blur(a,g):
    r=4; k=np.exp(-np.arange(-r,r+1)**2/(2*g*g)); k/=k.sum()
    for ax in(0,1):
        p=np.pad(a,[(r,r) if z==ax else (0,0) for z in(0,1)],mode='edge'); n=a.shape[ax]
        a=sum(k[i]*(p[i:i+n] if ax==0 else p[:,i:i+n]) for i in range(2*r+1))
    return a
S=304; H=S/2; N=12
Y,X=np.mgrid[0:S,0:S]
sin,cos,pi=math.sin,math.cos,math.pi
def tf(x=0,y=0,a=0,k=1,f=1):
    c,s=cos(a)*k,sin(a)*k
    return lambda p:[(x+f*q[0]*c-q[1]*s, y+f*q[0]*s+q[1]*c) for q in p]
I=tf()
def cat(*fs):
    def g(p):
        for f in reversed(fs): p=f(p)
        return p
    return g
def curve(p,closed=True,n=8):
    m=len(p); o=[]
    for i in range(m if closed else m-1):
        g=(lambda j:p[j%m]) if closed else (lambda j:p[max(0,min(m-1,j))])
        a,b,c,d=g(i-1),g(i),g(i+1),g(i+2)
        for j in range(n):
            u=j/n; o.append(tuple(.5*(2*b[z]+(c[z]-a[z])*u+(2*a[z]-5*b[z]+4*c[z]-d[z])*u*u+(3*b[z]-a[z]-3*c[z]+d[z])*u**3) for z in(0,1)))
    return o if closed else o+[p[-1]]
def ell(x,y,rx,ry=None,a0=0,a1=360,n=36): ry=ry or rx; return [(x+rx*cos(math.radians(a0+(a1-a0)*i/n)),y+ry*sin(math.radians(a0+(a1-a0)*i/n))) for i in range(n+1)]
def box(x0,y0,x1,y1): return [(x0,y0),(x1,y0),(x1,y1),(x0,y1)]
def star(x,y,R,r,n=4,a=0): return [(x+(R if i%2==0 else r)*sin(a+pi*i/n),y-(R if i%2==0 else r)*cos(a+pi*i/n)) for i in range(2*n)]
def hatch(a,T=15): # 0..1..0 across lines of the given direction
    v=((X*sin(a)-Y*cos(a))/T)%1; return np.abs(v*2-1)
HERE=os.path.dirname(os.path.abspath(__file__))
LIGHT=np.array([-.52,-.62,.59])
class C:
    def __init__(s,dark=False,k=1): s.dark=dark; s.k=k; s.ink=np.zeros((S,S),bool)|dark; s.y=0
    def mask(s,p,w=0):
        im=Image.new('L',(S,S),0); d=ImageDraw.Draw(im); q=[(x*s.k*H+H,(y*s.k+s.y)*H+H) for x,y in p]
        if w:
            W=w*s.k*H; d.line(q,fill=255,width=max(1,round(W)))
            for x,y in q: d.ellipse([x-W/2,y-W/2,x+W/2,y+W/2],fill=255)
        else: d.polygon(q,fill=255)
        return np.array(im)>127
    def part(s,p,mode='round',b=.14,tone=1.,a=.8,w=0,out=.028,gap=.0):
        """A solid thing: 'round' swells, 'edge' is ground like a blade, 'flat' has the same tone everywhere."""
        m=s.mask(p,w)
        if not m.any(): return m
        ys,xs=np.where(m); g=12; Z=(slice(max(0,ys.min()-g),ys.max()+g),slice(max(0,xs.min()-g),xs.max()+g)); mz=m[Z]
        away=edt(~mz)*(~mz); I=s.ink[Z]
        if gap: I[away<=(out+gap)*H]=False
        I[away<=out*H]=True
        if mode=='flat': t=np.full(mz.shape,float(tone))
        else:
            d=edt(mz); R=b*H*s.k
            h=np.sqrt(np.maximum(0,1-(1-np.minimum(d/R,1))**2))*R if mode=='round' else np.minimum(d,R)*.9
            h=blur(h,1.6); gy,gx=np.gradient(h); n=1/np.sqrt(gx*gx+gy*gy+1)
            t=(-gx*LIGHT[0]-gy*LIGHT[1]+LIGHT[2])*n*tone*1.15
            if s.dark: t=np.where((d<3.2)&(t<.5),1,t)      # light from behind parts it from the night
        t=np.clip((t-.22)/.5,0,1); I[mz]=(t<.06+.88*hatch(a)[Z])[mz]&(t<.97)[mz]
        return m
    def line(s,p,w=.035,black=True): s.ink[s.mask(p,w)]=black
    def fill(s,p,black=True): s.ink[s.mask(p)]=black
    def spark(s,x,y,R,n=4,a=0): # a star that is seen on everything
        if R<.03: return
        p=star(x,y,R,R*.3,n,a); 
        if not s.dark: s.fill(star(x,y,R*1.5+.03,R*.55+.02,n,a),False)
        else: s.fill(star(x,y,R*1.5+.03,R*.55+.02,n,a),True)
        s.fill(p,not s.dark)
    def burst(s,x,y,r0,r1,a0,a1,n=5,w=.05):
        for i in range(n):
            a=math.radians(a0+(a1-a0)*i/(n-1)); p=[(x+r0*cos(a),y+r0*sin(a)),(x+r1*cos(a),y+r1*sin(a))]
            s.line(p,w+.05,s.dark); s.line(p,w,not s.dark)
def swing(t): return .5-.5*cos(t/.6*pi) if t<.6 else max(0,1-((t-.6)/.15)**2) if t<.75 else 0 # up slowly, down quickly
def hit(t): return .74<=t<.93
# --- tools: the head is at 0,0, the handle goes down to 0,1
def handle(c,T,y0=-.16,y1=1.,w=.15): c.part(T([(-w/2,y0),(w/2,y0),(w/2*1.15,y1),(-w/2*1.15,y1)]),'round',w/2,.95,a=.2)
def hammer(c,T):
    handle(c,T,-.24); c.part(T(box(-.3,-.17,.3,.17)),'edge',.07)
    for x in(-1,1): c.part(T([(x*.28,-.2),(x*.46,-.26),(x*.46,.26),(x*.28,.2)]),'edge',.06)
def pick(c,T):
    handle(c,T,-.26); c.part(T(curve([(-.78,.3),(-.45,-.08),(0,-.24),(.45,-.08),(.78,.3)],False)+curve([(.78,.3),(.42,.12),(0,.06),(-.42,.12),(-.78,.3)],False)),'edge',.09)
    c.part(T(box(-.13,-.23,.13,.11)),'edge',.05)
def axe(c,T):
    handle(c,T,-.28)
    c.part(T([(.1,-.17),(-.1,-.17)]+curve([(-.16,-.17),(-.36,-.27),(-.56,-.5)],False)+curve([(-.56,-.5),(-.72,-.05),(-.6,.44)],False)+curve([(-.6,.44),(-.36,.22),(-.1,.15)],False)+[(.1,.15)]),'edge',.13)
    c.part(T([(.08,-.13),(.34,-.02),(.08,.11)]),'edge',.05)
def sword(c,T,L=1.35): # the point is at 0,-L
    c.part(T([(0,-L),(.115,-L+.24),(.1,0),(-.1,0),(-.115,-L+.24)]),'edge',.12,1.1); 
    c.part(T([(-.055,.05),(.055,.05),(.055,.36),(-.055,.36)]),'round',.06,.8); c.part(T(ell(0,.42,.1)),'round',.1)
    c.part(T(curve([(-.36,-.1),(-.18,-.04),(0,-.06),(.18,-.04),(.36,-.1),(.34,.04),(0,.09),(-.34,.04)])),'round',.07)
def sickle(c,T):
    handle(c,T,.42,1.,.17); c.part(T(curve([(0,.48),(.36,.22),(.42,-.24),(.1,-.6),(-.34,-.62),(-.62,-.4)],False)+curve([(-.62,-.4),(-.28,-.44),(.04,-.36),(.2,-.1),(.14,.18),(-.08,.4)],False)),'edge',.1)
def broom(c,T):
    handle(c,T,-1.15,.2,.11); c.part(T(curve([(-.1,.1),(.1,.1),(.27,.42),(.36,.86),(0,.8),(-.36,.86),(-.27,.42)])),'round',.22,.95,a=pi/2)
    for x in(-.2,-.07,.07,.2): c.line(T([(x*.55,.3),(x*1.2,.8)]),.03)
    c.line(T([(-.17,.22),(.17,.22)]),.07); 
def gauntlet(c,T): # an armoured fist round the handle
    c.part(T([(.1,.42),(.34,.4),(.62,.46),(.92,.22),(1.12,.98),(.72,.94),(.4,1.02),(.1,1.)]),'round',.2)
    c.line(T([(.62,.46),(.72,.94)]),.045)
    for i in range(4): c.part(T(curve([(-.24,.44+.145*i),(.02,.41+.145*i),(.24,.43+.145*i),(.25,.55+.145*i),(0,.56+.145*i),(-.24,.54+.145*i)])),'round',.09,1.05)
    c.part(T(curve([(.32,.42),(.12,.33),(-.12,.36),(-.12,.48),(.14,.5),(.34,.58)])),'round',.09,1.05)
# --- things
def anvil(c,T):
    c.part(T([(-.42,.3),(.36,.3),(.24,.02),(-.28,.02)]),'edge',.09,.8); c.part(T([(-.5,.44),(.44,.44),(.36,.26),(-.42,.26)]),'edge',.06)
    c.part(T(curve([(-.98,-.3),(-.7,-.12),(-.42,.06)],False)+[(.52,.06),(.52,-.3)]),'edge',.1,1.1)
def rock(c,T,open=0):
    P=[(-.7,.5),(-.78,.1),(-.5,-.32),(-.08,-.46),(.36,-.26),(.62,.14),(.6,.5)]; m=(-.2,-.02); q=(.2,.12)
    F=[([P[1],P[2],m],1),([P[2],P[3],m],1),([P[3],P[4],q,m],.62),([P[4],P[5],q],.42),([P[5],P[6],q],.2),([P[0],P[1],m],.56),([P[0],m,q,P[6]],.38)]
    c.part(T(P),'flat',tone=0)
    for p,t in F: c.part(T(p),'flat',tone=t*.72+.02 if t<1 else 1,out=.012,a=.5+t)
    if open: 
        z=[(-.2,-.46),(-.1,-.22),(-.26,-.04),(-.08,.2),(-.2,.46)]; c.line(T(z),.13,True); c.line(T(z),.05,False)
def coin(c,x,y,r,rays=0):
    c.part(ell(x,y,r),'edge',.05,1.1); c.fill(ell(x,y,r*.8),False); c.fill(star(x,y,r*.74,r*.3,8)); c.fill(ell(x,y,r*.2),False)
def coins(c,x,y,n,r=.24):
    for i in range(n): c.part(ell(x,y-i*.11+.05,r,.1,0,180)+ell(x,y-i*.11-.04,r,.1,180,360),'flat',tone=1); c.line(ell(x,y-i*.11-.04,r,.1,0,180),.025)
def dummy(c,T):
    c.part(T(box(-.07,.1,.07,.95)),'round',.07,.9); c.part(T(box(-.4,.86,.4,.98)),'edge',.05,.9)
    c.part(T(box(-.66,-.2,.66,-.05)),'round',.08,.9)
    for x in(-.52,.52): c.line(T([(x,-.2),(x,-.05)]),.06)
    c.part(T(curve([(-.27,-.26),(0,-.3),(.27,-.26),(.33,.12),(.2,.46),(-.2,.46),(-.33,.12)])),'flat',tone=1)
    c.line(T(ell(0,.08,.2)),.06); c.fill(T(ell(0,.08,.08)))
    c.part(T(curve([(-.2,-.62),(0,-.76),(.2,-.62),(.19,-.4),(0,-.27),(-.19,-.4)])),'flat',tone=1)
    for x in(-.085,.085): c.line(T([(x-.045,-.56),(x+.045,-.47)]),.035); c.line(T([(x+.045,-.56),(x-.045,-.47)]),.035)
    c.line(T([(-.14,-.31),(.14,-.31)]),.05)
def shield(c,T,crack=0):
    P=curve([(0,-.62),(.28,-.56),(.52,-.6)],False)+curve([(.52,-.6),(.52,0),(.3,.42),(0,.7)],False); P=P+[(-x,y) for x,y in reversed(P)]
    c.part(T(P),'edge',.09); q=tf(0,0,0,.76); c.part(T(q([p for p in P if p[0]>=0]+[(0,-.62)])),'flat',tone=0,out=0); c.part(T(q([p for p in P if p[0]<=0]+[(0,.7)])),'flat',tone=1,out=.01)
    if crack>.05:
        z=[(.08,-.64),(-.06,-.34),(.12,-.1),(-.1,.16),(.06,.4),(-.02,.7)]; c.line(T(z),.09+.1*crack,True); c.line(T(z),.1*crack+.02,False)
def log(c):
    c.part([(-.84,.3),(.34,.3),(.34,.8),(-.84,.8)]+ell(-.84,.55,.12,.25,90,270),'round',.26,.95,a=0); c.part(ell(.34,.55,.17,.25),'flat',tone=1); c.line(ell(.34,.55,.09,.14),.035); c.fill(ell(.34,.55,.03,.05))
def ear(c,T):
    c.line(T([(0,1.1),(0,0)]),.12,c.dark); c.line(T([(0,1.1),(0,0)]),.06,not c.dark)
    for i in range(4):
        for z in(-1,1): c.part(T(curve([(0,.22-.19*i),(z*.17,.06-.19*i),(z*.2,-.16-.19*i),(z*.03,-.02-.19*i)])),'round',.06,1.15)
    c.part(T(curve([(0,-.86),(.08,-.66),(0,-.5),(-.08,-.66)])),'round',.06,1.15)
def eye(c,x,y,r,look=(0,0)):
    c.part(curve([(x-r,y),(x-r*.5,y-r*.5),(x,y-r*.62),(x+r*.5,y-r*.5),(x+r,y),(x+r*.5,y+r*.45),(x,y+r*.58),(x-r*.5,y+r*.45)]),'flat',tone=1,out=.04)
    a,b=x+look[0],y+look[1]; c.fill(ell(a,b,r*.42)); c.fill(ell(a-r*.13,b-r*.14,r*.12),False)
def anchor(c,T):
    c.part(T(box(-.085,-.42,.085,.72)),'round',.09); c.part(T(curve([(-.42,-.36),(0,-.4),(.42,-.36),(.42,-.22),(0,-.24),(-.42,-.22)])),'round',.07)
    c.line(T(ell(0,-.62,.17)),.17); c.line(T(ell(0,-.62,.17)),.075,False)
    c.part(T(curve([(-.74,.16),(-.5,.52),(0,.66),(.5,.52),(.74,.16)],False)+curve([(.74,.16),(.52,.76),(0,.92),(-.52,.76),(-.74,.16)],False)),'round',.1)
    for z in(-1,1): c.part(T([(z*.86,-.04),(z*.46,.3),(z*.86,.42)]),'edge',.09)
def our_ship():
    """Return the ink of the ship of the game, from the sheet of the actors, only black and white."""
    im=Image.open(os.path.join(HERE,'actors_sheet.png')).convert('RGBA').crop((11*160,0,12*160,160)); g=Image.new('RGBA',im.size,'white'); g.alpha_composite(im)
    a=np.array(g.convert('RGB').resize((640,640),Image.LANCZOS)).astype(float); red=(a[...,0]-a[...,1])/150
    black=a[...,0]<110; shadow=blur(blur(np.clip(red,0,1),3),3)>.62       # the hatched red is white, in the shadow black
    ink=black|shadow; ink[int(640*.8):]=False                             # without its water
    return Image.fromarray((ink*255).astype('uint8'))
def ship(c,x,y,a,k): # K: its width and height
    n=round(k*S/2); im=OUR_SHIP.resize((n,n),Image.LANCZOS).rotate(-math.degrees(a),Image.BICUBIC,center=(n/2,n*.75))
    m=Image.new('L',(S,S),0); m.paste(im,(round((x+1)*H-n/2),round((y+1)*H-n/2))); c.ink|=np.array(m)>110
def waves(c,t,y=.72):
    p=[(-1.1+.08*i,y+.05*sin(i*1.1+2*pi*t)) for i in range(29)]; c.fill(p+[(1.1,1.1),(-1.1,1.1)],c.dark); c.line(p,.06,not c.dark); c.line([(x+.1,yy+.16) for x,yy in p],.045,not c.dark)
def horse(c,T): # a head like in chess, looks to the left
    c.part(T(curve([(.62,.95),(.6,.3),(.44,-.24),(.2,-.52),(.14,-.8),(.0,-.6),(-.18,-.52),(-.4,-.22),(-.68,.1),(-.74,.3),(-.6,.44),(-.44,.36),(-.2,.24),(-.04,.24),(-.12,.52),(-.3,.95)])),'round',.3,1.05)
    c.part(T(curve([(.16,-.7),(.42,-.46),(.72,-.02),(.86,.56),(.84,.95),(.62,.95),(.6,.4),(.44,-.02),(.24,-.32),(.1,-.5)])),'flat',tone=0)
    for i in range(3): c.line(T(curve([(.3+.12*i,-.42+.26*i),(.5+.08*i,-.12+.27*i),(.66+.05*i,.24+.26*i)],False)),.03,False)
    c.fill(T(ell(-.16,-.2,.07,.055))); c.fill(T(ell(-.62,.2,.045))); c.line(T([(-.68,.36),(-.46,.26)]),.035)
    c.line(T([(-.44,-.18),(-.28,.28)]),.05); c.line(T([(-.32,.12),(.06,-.44)]),.05); c.line(T(curve([(-.3,.2),(.1,.5),(.6,.6)],False)),.05)
def hourglass(c):
    c.part([(-.4,-.66),(.4,-.66),(.36,-.32),(.07,0),(.36,.32),(.4,.66),(-.4,.66),(-.36,.32),(-.07,0),(-.36,-.32)],'flat',tone=1)
    c.fill(curve([(-.36,.64),(-.2,.4),(0,.26),(.2,.4),(.36,.64)],False)); c.line([(-.24,-.5),(-.2,-.32),(-.06,-.14)],.03)
    for z in(-1,1): c.part(box(-.54,z*.73-.09,.54,z*.73+.09),'round',.09); c.part(box(z*.47-.045,-.66,z*.47+.045,.66),'round',.05)
def flame(c,x,y,L,t,a):
    T=tf(x,y,a); w=lambda i:.09*sin(i*2+t*4*pi)
    c.part(T(curve([(0,-.05),(.3*L,-.17+w(1)),(.62*L,-.3+w(2)),(1.1*L,-.24+w(3)),(.86*L,-.04),(1.2*L,.06+w(4)),(.8*L,.12),(.96*L,.32+w(5)),(.5*L,.22+w(6)),(0,.07)])),'flat',tone=1)
    c.fill(T(curve([(.1,0),(.4*L,-.07+w(1)/2),(.76*L,w(2)/2),(.4*L,.09)])))
def dragon(c,T,jaw=0): # looks to the left
    c.part(T(curve([(.98,.92),(.9,.2),(.62,-.22),(.36,-.3),(.1,.1),(.32,.4),(.3,.98)])),'round',.24)
    for i in range(4): c.part(T([(.62+.1*i,-.26+.24*i),(.96+.04*i,-.36+.27*i),(.8+.06*i,.0+.25*i)]),'flat',tone=0)
    c.part(T(curve([(.44,.16+jaw*.1),(.1,.24+jaw*.2),(-.34,.2+jaw*.36),(-.52,.12+jaw*.4),(-.3,.36+jaw*.4),(.12,.46+jaw*.2),(.42,.36)])),'round',.1)
    for z in(0,1): c.part(T(curve([(.3+.14*z,-.3),(.52+.12*z,-.6),(.9+.06*z,-.72+.16*z),(.7+.1*z,-.44),(.52+.1*z,-.16)])),'round',.09)
    c.part(T(curve([(.56,-.12),(.34,-.36),(.06,-.38),(-.18,-.2),(-.5,-.18),(-.66,-.06),(-.62,.1),(-.3,.12),(.1,.16),(.42,.24)])),'round',.2,1.1)
    for x in(-.52,-.34,-.16): c.part(T([(x-.05,.1),(x+.06,.1),(x,.24)]),'flat',tone=1,out=.015)
    c.fill(T([(.0,-.16),(.24,-.26),(.2,-.08)])); c.fill(T(ell(.13,-.16,.03)),False); c.fill(T(ell(-.52,-.06,.04))); c.line(T([(-.06,-.24),(.26,-.34)]),.045)
# --- folk: heads
def dwarf(c,T,gem=False):
    for z in(-1,1): c.part(T(curve([(z*.4,-.36),(z*.66,-.44),(z*.76,-.84),(z*.94,-.42),(z*.74,-.14),(z*.42,-.12)])),'round',.13)
    c.part(T(curve([(-.46,-.1),(.46,-.1),(.5,.24),(.36,.62),(0,.98),(-.36,.62),(-.5,.24)])),'flat',tone=1)
    for x in(-.3,-.15,0,.15,.3): c.line(T(curve([(x*1.15,.34),(x*1.1+.03,.54),(x*.5,.8)],False)),.035)
    c.part(T(ell(0,-.12,.45,.5,180,360)),'edge',.12); c.part(T(box(-.5,-.2,.5,-.04)),'edge',.05); c.part(T(box(-.07,-.62,.07,-.1)),'edge',.05)
    for z in(-1,1): c.fill(T(ell(z*.2,.07,.055))); c.line(T([(z*.32,-.0),(z*.1,.02)]),.05)
    for z in(-1,1): c.part(T(curve([(0,.25),(z*.2,.2),(z*.46,.32),(z*.3,.4),(z*.08,.38)])),'flat',tone=1)
    c.part(T(ell(0,.17,.13,.11)),'round',.1,1.1)
def knight(c,T):
    c.part(T(curve([(.0,-.58),(.1,-.96),(.5,-.94),(.8,-.6),(.82,-.2),(.6,-.42),(.34,-.52)])),'round',.14)
    c.part(T(curve([(-.4,.62),(-.5,.0),(-.4,-.44),(0,-.66),(.4,-.44),(.5,.0),(.4,.62),(0,.78)])),'round',.18,1.35)
    c.fill(T([(-.46,-.12),(-.05,-.04),(-.05,.06),(-.44,-.0)])); c.fill(T([(.46,-.12),(.05,-.04),(.05,.06),(.44,-.0)])); c.line(T([(0,-.62),(0,.74)]),.05)
    for x in(-.26,-.15,.15,.26): c.line(T([(x,.24),(x,.44)]),.045)
def wizard(c,T):
    c.part(T(curve([(-.34,-.02),(.34,-.02),(.38,.3),(.22,.7),(.06,1.05),(-.22,.7),(-.38,.3)])),'flat',tone=1)
    for x in(-.2,-.07,.07,.2): c.line(T(curve([(x*1.2,.34),(x*1.1,.6),(x*.4,.86)],False)),.03)
    for z in(-1,1): c.fill(T(ell(z*.15,.1,.05))); c.line(T([(z*.28,.03),(z*.07,.03)]),.06)
    c.part(T(curve([(0,.1),(.09,.26),(0,.31),(-.09,.26)])),'round',.07,1.1)
    c.part(T([(-.44,-.06)]+curve([(-.44,-.06),(-.26,-.5),(-.02,-.86),(.34,-.98)],False)+curve([(.34,-.98),(.2,-.7),(.3,-.4),(.44,-.06)],False)),'round',.3,.95)
    c.part(T(curve([(-.72,.04),(-.4,-.12),(0,-.16),(.4,-.12),(.72,.04),(.4,.06),(0,.02),(-.4,.06)])),'round',.09); c.fill(T(star(-.02,-.4,.17,.07,5)),False); c.line(T(star(-.02,-.4,.17,.07,5)+[star(-.02,-.4,.17,.07,5)[0]]),.02)
def farmer(c,T):
    c.part(T(curve([(-.34,-.06),(.34,-.06),(.36,.24),(.2,.56),(0,.64),(-.2,.56),(-.36,.24)])),'flat',tone=1)
    for z in(-1,1): c.fill(T(ell(z*.15,.14,.05)))
    c.line(T(curve([(-.15,.4),(0,.47),(.15,.4)],False)),.045); c.part(T(ell(0,.25,.08)),'round',.07,1.1)
    c.part(T(curve([(-.34,-.12),(-.28,-.5),(0,-.6),(.28,-.5),(.34,-.12)])),'round',.2); c.line(T([(-.33,-.2),(.33,-.2)]),.09)
    c.part(T(curve([(-.86,.06),(-.4,-.14),(0,-.18),(.4,-.14),(.86,.06),(.4,.06),(0,.02),(-.4,.06)])),'round',.1)
def fist(c,T,y=.72): c.part(T(curve([(-.18,y-.15),(.18,y-.15),(.2,y+.15),(-.18,y+.15)])),'flat',tone=1); [c.line(T([(-.17,y-.05+.1*i),(.03,y-.05+.1*i)]),.03) for i in(0,1)]
def dust(c,x,y,t,n=3):
    if t<.75:
        for i in range(n): c.part(ell(x-.17*i*(1+t),y-.12*(i%2)-.25*t,.1-.06*t),'flat',tone=1,out=.03)
OUR_SHIP=our_ship()
# --- the pictures
# the rows of the sheets, the same order as +SYMBOL-PICTURES+ in gui.lisp
NAMES=['build','train','stone','gold','fight','wood','grain','search','repair','clear','anchor','board','mount','exhausted','trade']
def sack(c,T):
    c.part(T(curve([(-.1,-.3),(.1,-.3),(.36,.06),(.38,.4),(0,.5),(-.38,.4),(-.36,.06)])),'round',.22); c.part(T([(-.17,-.52),(0,-.44),(.17,-.52),(.1,-.3),(-.1,-.3)]),'flat',tone=1); c.line(T([(-.12,-.3),(.12,-.3)]),.07)
def scales(c,a,hand=False): # a merchant's scales: a sack against gold
    c.part(box(-.05,-.62,.05,.74),'round',.05,.9); c.part(curve([(-.36,.86),(-.2,.72),(.2,.72),(.36,.86)],False),'edge',.06)
    p=[(z*.66*cos(a),-.6+z*.66*sin(a)) for z in(-1,1)]; c.line(p,.12); c.line(p,.045,False); c.part(ell(0,-.62,.11),'round',.1,1.1)
    for i,(x,y) in enumerate(p):
        for z in(-.27,.27): c.line([(x,y),(x+z,y+.74)],.03)
        sack(c,tf(x,y+.52,0,.42)) if i==0 else coins(c,x,y+.68,3,.2)
        c.part(ell(x,y+.74,.33,.17,0,180),'round',.12)
    if hand: gauntlet(c,tf(-.02,-.02,0,.62))
def twinkle(c,t,ps):
    for i,(x,y,r) in enumerate(ps):
        q=(t+i/len(ps))%1; c.spark(x,y,r*max(0,sin(q*2*pi)))
def tools(c,n,t,hand=False):
    s=swing(t); w=sin(2*pi*t); g=(lambda T:gauntlet(c,T)) if hand else (lambda T:None)
    def strike(f,x,y,k,a0,a1): # turns round the end of the handle
        a=a0+(a1-a0)*s; T=tf(x+k*sin(a),y-k*cos(a),a,k); f(c,T); g(T)
    if n=='build': anvil(c,tf(-.12,.46,0,.8)); strike(hammer,.62,.24,.92,-1.5,-.35); hit(t) and c.burst(-.3,.2,.3,.56,-190,-80)
    if n=='train':
        dummy(c,tf(-.2,.08+0,(-.12 if hit(t) else 0),.86)); a=-1.25+1.0*s; sword(c,tf(.66,.34,a,.78))
        if hand: gauntlet(c,cat(tf(.66,.34,a,.6),tf(0,-.48)))
        hit(t) and c.burst(.06,-.06,.12,.34,-150,30)
    if n=='stone': rock(c,tf(-.3,.42,0,.74),hit(t)); strike(pick,.6,.5,1.05,-.98,-.1); hit(t) and c.burst(-.3,.02,.2,.46,-200,-60)
    if n=='gold': coins(c,.0,.7,2); coins(c,-.62,.62,3); coin(c,-.32,.4,.34); strike(pick,.62,.5,1.05,-.9,-.1); twinkle(c,t,((-.66,-.3,.24),(-.05,.66,.2),(-.62,.3,.22)))
    if n=='fight':
        k=.5+.5*cos(2*pi*t)
        for z in(-1,1):
            a=z*(.48+.36*k); T=tf(-z*.42-z*.06*k,.44,a,.9); sword(c,T); hand and gauntlet(c,cat(tf(-z*.42-z*.06*k,.44,a,.62,-z),tf(0,-.48)))
        k<.35 and c.spark(0,-.12,.36,6,t*3)
    if n=='wood': log(c); strike(axe,.7,.3,.98,-1.05,-.1); hit(t) and c.burst(-.26,.2,.24,.48,-190,-80)
    if n=='grain':
        for i,x in enumerate((-.56,-.28,.0)): ear(c,tf(x,-.02+.08*(i%2),.1*sin(2*pi*t+i),.8))
        a=.15+.4*w; T=tf(.36,.12,a,.84); sickle(c,T); g(cat(T,tf(0,.22)))
    if n=='search':
        dx,dy=.1*cos(2*pi*t),.08*sin(2*pi*t); T=tf(-.14+dx,-.14+dy,-.8,1); handle(c,T,.44,1.15,.2); c.part(ell(-.14+dx,-.14+dy,.56),'edge',.07); c.fill(ell(-.14+dx,-.14+dy,.43),False); eye(c,-.14+dx,-.14+dy,.35,(dx*.8,dy*.8)); hand and g(cat(T,tf(0,.36,0,.75)))
    if n=='repair': shield(c,tf(-.16,.1,0,1.04),1-t if t>.2 else 1); strike(hammer,.72,.48,.88,-1.0,-.25); hit(t) and c.burst(-.12,-.02,.26,.46,-200,20)
    if n=='clear': T=tf(.02+.16*w,.0,.35-.25*w,.82); broom(c,T); hand and g(cat(T,tf(0,-1.0,0,.8))); dust(c,-.46,.6,t)
    if n=='anchor': anchor(c,tf(0,-.04,.2*w,.88))
    if n=='board': ship(c,-.02,-.02+.03*w,.07*w,1.72); waves(c,t,.5)
    if n=='mount': horse(c,tf(.0,.04-.07*abs(w),.1*w,.86))
    if n=='exhausted': c.k*=.86; hourglass(c)
    if n=='trade': scales(c,.2*w,hand); twinkle(c,t,((.62,-.28,.18),(-.2,.36,.15)))
def folk(c,n,t):
    s=swing(t); w=sin(2*pi*t); up=.03*s
    def strike(f,x,y,k,a0,a1,h=.8): a=a0+(a1-a0)*s; T=tf(x+k*sin(a),y-k*cos(a),a,k); f(c,T); fist(c,T,h)
    if n=='build': dwarf(c,tf(.4,-.1-up,.05,.66)); anvil(c,tf(-.44,.6,0,.62)); strike(hammer,.2,.44,.74,-1.5,-.62); hit(t) and c.burst(-.54,.36,.2,.42,-190,-70)
    if n=='train': dummy(c,tf(-.46,.14,-.14 if hit(t) else 0,.76)); knight(c,tf(.4,-.2-up,-.05,.6)); a=-1.2+.75*s; T=tf(.28,.46,a,.62); sword(c,T); fist(c,T,.2); hit(t) and c.burst(-.4,.1,.12,.32,-150,30)
    if n=='stone': dwarf(c,tf(.42,-.1-up,.05,.66)); rock(c,tf(-.46,.56,0,.6),hit(t)); strike(pick,.24,.56,.82,-1.2,-.6); hit(t) and c.burst(-.52,.2,.14,.36,-200,-60)
    if n=='gold': dwarf(c,tf(0,-.2,.06*w,.86)); [coins(c,x,.86,k) for x,k in((-.52,3),(.52,2))]; coin(c,0,.56,.32); twinkle(c,t,((-.5,.42,.22),(.3,.3,.24),(.56,.52,.2)))
    if n=='fight':
        k=.5+.5*cos(2*pi*t); dragon(c,tf(.3,-.02,.05*w,.8),1-k); flame(c,-.16,.1,.62*(1-k)+.02,t,pi-.05) if k<.7 else None
        T=tf(-.5+.12*k,.52,.15+.25*k,.78); sword(c,T); fist(c,T,.2)
    if n=='wood': c.part(box(-.86,-1,-.5,1),'round',.18,.9,a=pi/2); c.part([(-.5,-.06),(-.72,.14),(-.5,.34)],'flat',tone=1); dwarf(c,tf(.44,-.1-up,.05,.66)); strike(axe,.2,.56,.74,-.95,-.3); hit(t) and c.burst(-.5,.02,.12,.36,-140,-20)
    if n=='grain': farmer(c,tf(.12,-.1,.05*w,.94)); [ear(c,tf(x,.3,.1*sin(2*pi*t+x*9),.62)) for x in(-.6,-.36)]; T=tf(.36+.08*w,.42,.3*w-.1,.6); sickle(c,T); fist(c,T,.8)
    if n=='search': wizard(c,tf(.0,-.16,.04*w,.86)); c.part(ell(0,.62,.36),'round',.36,1.2); eye(c,.0,.62,.25,(.08*w,0)); twinkle(c,t,((-.6,.4,.22),(.6,.34,.24),(-.5,-.4,.2)))
    if n=='repair': dwarf(c,tf(.42,-.1-up,.05,.66)); shield(c,tf(-.44,.3,0,.72),1-t if t>.2 else 1); strike(hammer,.26,.6,.76,-1.1,-.5); hit(t) and c.burst(-.4,.24,.18,.36,-200,20)
    if n=='clear': farmer(c,tf(.24,-.24,.04*w,.8)); T=tf(-.12+.14*w,.12,.3-.22*w,.72); broom(c,T); fist(c,T,-.3); dust(c,-.52,.62,t)
    if n=='anchor': dwarf(c,tf(.34,-.26,0,.66)); anchor(c,tf(-.2,.2+.06*w,.12*w,.72)); waves(c,t,.8)
    if n=='board': dwarf(c,tf(.12,-.46-.0+.05*w,.09*w,.5)); ship_hull(c,tf(0,.14,.09*w,.86)); waves(c,t,.58)
    if n=='mount': knight(c,tf(.36,-.38-.07*abs(w),.08*w,.5)); horse(c,tf(-.18,.3-.07*abs(w),.1*w,.74))
    if n=='exhausted': dwarf(c,tf(0,.02,.22,.88)); 
    if n=='exhausted':
        for i,(x,y) in enumerate(((.42,-.56),(.66,-.3))): c.line([(x-.1,y-.1),(x+.1,y-.1),(x-.1,y+.1),(x+.1,y+.1)],.12,False); c.line([(x-.1,y-.1),(x+.1,y-.1),(x-.1,y+.1),(x+.1,y+.1)],.05)
    if n=='trade': farmer(c,tf(.0,-.3,.05*w,.82)); sack(c,tf(-.52,.5+.05*w,0,.76)); coins(c,.52,.8,3,.26); coin(c,.5,.3-.08*abs(w),.24); twinkle(c,t,((.76,.1,.2),(.24,.42,.18)))
def ship_hull(c,T):
    c.part(T(curve([(-.9,-.5),(-.72,-.52),(-.66,.0),(-.4,.22),(0,.27),(.4,.22),(.68,.0),(.76,-.46),(.92,-.42),(.82,.2),(.5,.62),(0,.7),(-.5,.62),(-.82,.2)])),'round',.2,a=0)
    c.part(T(curve([(-.76,-.4),(-.72,-.66),(-.94,-.74),(-1.08,-.54),(-.9,-.5),(-.86,-.34)])),'round',.08)
    for x in(-.45,-.15,.15,.45): c.part(T(ell(x,.31,.14)),'edge',.05); c.fill(T(ell(x,.31,.05)))
SIZE=128 # of a picture in the sheets
def picture(style,n,t):
    c=C(k=.92 if style=='folk' else .88)
    if style=='folk': folk(c,n,t)
    else: tools(c,n,t,style=='hands')
    ink=Image.fromarray(np.where(c.ink,0,255).astype('uint8')).resize((SIZE,SIZE),Image.BOX)
    r=(np.arange(S)+.5)/S*2-1; disc=np.hypot(*np.meshgrid(r,r))<=.9
    im=Image.new('LA',(SIZE,SIZE),(255,0)); alpha=Image.fromarray((disc*255).astype('uint8')).resize((SIZE,SIZE),Image.BOX)
    im.paste(ink.convert('LA'),(0,0)); im.putalpha(alpha); a=np.array(im); a[a[...,1]==0]=(255,0); return Image.fromarray(a,'LA')
def sheet(style):
    im=Image.new('LA',(SIZE*N,SIZE*len(NAMES)),(255,0))
    for y,n in enumerate(NAMES):
        for i in range(N): im.paste(picture(style,n,i/N),(i*SIZE,y*SIZE))
    im.save(os.path.join(HERE,f'symbols-{style}.png'),optimize=True)
if __name__=='__main__':
    with Pool(3) as pool: pool.map(sheet,('tools','hands','folk'))
