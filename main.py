import json,os,urllib.request as U
PC=int.bit_count
ST=[[],[],[]];JP=[[],[],[]]
for k in range(32):
    r,i=divmod(k,4);c=2*i+r%2
    for t,D in enumerate(((1,),(-1,),(1,-1))):
        s=[];j=[]
        for dr in D:
            for dc in(-1,1):
                x,y=r+dr,c+dc
                if 0<=x<8 and 0<=y<8:
                    s+=[1<<x*4+y//2]
                    u,v=x+dr,y+dc
                    if 0<=u<8 and 0<=v<8:j+=[(1<<x*4+y//2,1<<u*4+v//2,u*4+v//2)]
        ST[t]+=[s];JP[t]+=[j]
FAR=(0xF0000000,15)
LIM=14000
INF=99999

def J(k,t,f,op,E,cm,out,s):
    e=0
    for a,l,i in JP[t][k]:
        if op&a and E&l:
            e=1
            if t<2 and l&FAR[s]:out+=[(f,l,cm|a)]
            else:J(i,t,f,op^a,(E|1<<k|a)^l,cm|a,out,s)
    if not e and cm:out+=[(f,1<<k,cm)]

def gen(B,W,K,s):
    o=B|W;me=(B,W)[s];op=(W,B)[s];E=~o&0xFFFFFFFF;out=[];m=me
    while m:
        f=m&-m;m^=f;k=f.bit_length()-1
        J(k,2 if K&f else s,f,op,E|f,0,out,s)
    if not out:
        m=me
        while m:
            f=m&-m;m^=f;k=f.bit_length()-1
            for d in ST[2 if K&f else s][k]:
                if E&d:out+=[(f,d,0)]
    return out

def mk(B,W,K,s,f,t,c):
    if s:W^=f|t;B&=~c
    else:B^=f|t;W&=~c
    K&=~c
    if K&f:K^=f|t
    elif t&FAR[s]:K|=t
    return B,W,K

RB=[sum(1<<(r*4+i) for r in range(j,8) for i in range(4)) for j in range(8)]
RW=[sum(1<<(r*4+i) for r in range(0,j+1) for i in range(4)) for j in range(8)]
CEN=sum(1<<(r*4+i) for r in range(2,6) for i in range(4) if 2<=2*i+r%2<=5)

def ev(B,W,K,s):
    bm=B&~K;wm=W&~K
    v=100*(PC(bm)-PC(wm))+160*(PC(B&K)-PC(W&K))
    for j in range(1,8):v+=2*(PC(bm&RB[j])-PC(wm&RW[7-j]))
    v+=10*(PC(bm&10)-PC(wm&0x50000000))+4*(PC(B&CEN)-PC(W&CEN))
    return -v if s else v

class A(Exception):pass
T={}
N=0

def S(B,W,K,s,d,a,b):
    global N
    N+=1
    if N>LIM:raise A
    ms=gen(B,W,K,s)
    if not ms:return-3000-d
    if d<=0 and not ms[0][2]:return ev(B,W,K,s)
    z=B|W<<32|K<<64|s<<96
    e=T.get(z);h=None
    if e:
        if e[0]>=d:
            v=e[1];fl=e[2]
            if fl==0 or fl==1 and v>=b or fl==2 and v<=a:return v
        h=e[3]
    if h in ms:ms.remove(h);ms=[h]+ms
    a0=a;bm=None;bv=-INF
    for m in ms:
        v=-S(*mk(B,W,K,s,*m),1-s,d-1,-b,-a)
        if v>bv:
            bv=v;bm=m
            if v>a:
                a=v
                if a>=b:break
    if d>0:T[z]=(d,bv,0 if a0<bv<b else 2 if bv<=a0 else 1,bm)
    return bv

def pm(m):
    p=[(int(m[i+1])-1,ord(m[i])-97)for i in range(0,len(m),2)];c=0
    for(r,x),(q,y)in zip(p,p[1:]):
        if abs(r-q)>1:c|=1<<(r+q)//2*4+(x+y)//4
    return 1<<p[0][0]*4+p[0][1]//2,1<<p[-1][0]*4+p[-1][1]//2,c

def think(B,W,K,s,ms):
    global N
    N=0;best=ms[0];d=1
    try:
        while d<60:
            a=-INF;cur=None
            for m in([best]+[x for x in ms if x!=best]):
                v=-S(*mk(B,W,K,s,*m),1-s,d-1,-INF,-a)
                if v>a:a=v;cur=m
            best=cur;d+=1
            if abs(a)>2900:break
    except A:
        if cur:best=cur
    return best,d

def main():
    E=os.environ['MAKEFUN_ENV_URL']
    def P(p,b):
        r=U.Request(E+p,json.dumps(b).encode(),{'content-type':'application/json'})
        return json.load(U.urlopen(r))
    while 1:
        g=P('/game',{})
        if g['status']=='done':break
        T.clear()
        while g['status']=='your_move':
            L=g['legal_moves']
            if len(L)==1:mv=L[0]
            else:
                q=g['position'].split()
                B=W=K=0
                for i,ch in enumerate(q[0]):
                    if ch in'bB':B|=1<<i
                    if ch in'wW':W|=1<<i
                    if ch in'BW':K|=1<<i
                D={pm(x):x for x in L}
                mv=D[think(B,W,K,q[1]=='w' and 1 or 0,list(D))[0]]
            g=P('/move',{'game':g['game'],'move':mv})

if __name__=='__main__':main()
