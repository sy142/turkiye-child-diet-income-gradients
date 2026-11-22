import numpy as np
# ---------- dönüşümler ----------
M1=np.array([[0.4122214708,0.5363325363,0.0514459929],[0.2119034982,0.6806995451,0.1073969566],[0.0883024619,0.2817188376,0.6299787005]])
M2=np.array([[0.2104542553,0.7936177850,-0.0040720468],[1.9779984951,-2.4285922050,0.4505937099],[0.0259040371,0.7827717662,-0.8086757660]])
def srgb2lin(c): c=np.asarray(c,float); return np.where(c<=0.04045,c/12.92,((c+0.055)/1.055)**2.4)
def lin2srgb(c): c=np.asarray(c,float); return np.where(c<=0.0031308,12.92*c,1.055*np.clip(c,0,None)**(1/2.4)-0.055)
def hex2rgb(h): h=h.lstrip('#'); return np.array([int(h[i:i+2],16)/255 for i in (0,2,4)])
def rgb2hex(r): r=np.clip(np.round(np.asarray(r)*255),0,255).astype(int); return '#%02X%02X%02X'%tuple(r)
def lin2oklab(l): lms=M1@l; return M2@np.cbrt(lms)
def oklab2lin(lab):
    lms_=np.linalg.inv(M2)@lab; return np.linalg.inv(M1)@(lms_**3)
def oklch2hex(L,C,H):
    a=C*np.cos(np.radians(H)); b=C*np.sin(np.radians(H)); lin=oklab2lin(np.array([L,a,b]))
    ing = np.all(lin>=-1e-4) and np.all(lin<=1+1e-4)
    return rgb2hex(lin2srgb(np.clip(lin,0,1))), ing
def hex2oklch(h):
    L,a,b=lin2oklab(srgb2lin(hex2rgb(h))); return L,np.hypot(a,b),np.degrees(np.arctan2(b,a))%360
XYZ=np.array([[0.4124564,0.3575761,0.1804375],[0.2126729,0.7151522,0.0721750],[0.0193339,0.1191920,0.9503041]])
WN=np.array([0.95047,1.0,1.08883])
def lin2lab(l):
    x=(XYZ@l)/WN; f=np.where(x>216/24389,np.cbrt(x),(24389/27*x+16)/116)
    return np.array([116*f[1]-16,500*(f[0]-f[1]),200*(f[1]-f[2])])
def hex2lab(h): return lin2lab(srgb2lin(hex2rgb(h)))
MACH={'deut':np.array([[0.367322,0.860646,-0.227968],[0.280085,0.672501,0.047413],[-0.011820,0.042940,0.968881]]),
      'prot':np.array([[0.152286,1.052583,-0.204868],[0.114503,0.786281,0.099216],[-0.003882,-0.048116,1.051998]]),
      'trit':np.array([[1.255528,-0.076749,-0.178779],[-0.078411,0.930809,0.147602],[0.004733,0.691367,0.303900]])}
def sim_lab(h,kind):
    l=srgb2lin(hex2rgb(h))
    if kind=='norm': return lin2lab(l)
    if kind=='gri':
        y=XYZ[1]@l; return np.array([lin2lab(np.array([y,y,y]))[0],0,0])
    s=np.clip(MACH[kind]@l,0,1); return lin2lab(s)
def de00(l1,l2):
    L1,a1,b1=l1; L2,a2,b2=l2
    C1=np.hypot(a1,b1); C2=np.hypot(a2,b2); Cb=(C1+C2)/2
    G=0.5*(1-np.sqrt(Cb**7/(Cb**7+25**7)))
    a1p=(1+G)*a1; a2p=(1+G)*a2; C1p=np.hypot(a1p,b1); C2p=np.hypot(a2p,b2)
    h1p=np.degrees(np.arctan2(b1,a1p))%360; h2p=np.degrees(np.arctan2(b2,a2p))%360
    dLp=L2-L1; dCp=C2p-C1p
    dh=h2p-h1p
    if C1p*C2p==0: dh=0
    elif dh>180: dh-=360
    elif dh<-180: dh+=360
    dHp=2*np.sqrt(C1p*C2p)*np.sin(np.radians(dh/2))
    Lbp=(L1+L2)/2; Cbp=(C1p+C2p)/2
    if C1p*C2p==0: hbp=h1p+h2p
    elif abs(h1p-h2p)<=180: hbp=(h1p+h2p)/2
    elif h1p+h2p<360: hbp=(h1p+h2p+360)/2
    else: hbp=(h1p+h2p-360)/2
    T=1-0.17*np.cos(np.radians(hbp-30))+0.24*np.cos(np.radians(2*hbp))+0.32*np.cos(np.radians(3*hbp+6))-0.20*np.cos(np.radians(4*hbp-63))
    dth=30*np.exp(-((hbp-275)/25)**2); RC=2*np.sqrt(Cbp**7/(Cbp**7+25**7))
    SL=1+0.015*(Lbp-50)**2/np.sqrt(20+(Lbp-50)**2); SC=1+0.045*Cbp; SH=1+0.015*Cbp*T; RT=-np.sin(np.radians(2*dth))*RC
    return float(np.sqrt((dLp/SL)**2+(dCp/SC)**2+(dHp/SH)**2+RT*(dCp/SC)*(dHp/SH)))
def de(h1,h2,kind='norm'): return de00(sim_lab(h1,kind),sim_lab(h2,kind))
def goruntu_sim(rgb, kind):
    lin = srgb2lin(np.asarray(rgb, float) / 255.0)
    if kind == 'gri':
        y = lin @ XYZ[1]
        out = np.repeat(y[..., None], 3, axis=-1)
    else:
        out = np.clip(lin @ MACH[kind].T, 0, 1)
    return np.clip(np.round(lin2srgb(out) * 255), 0, 255).astype(np.uint8)
def cift_tablosu(renkler, turler=('norm', 'deut', 'prot', 'trit', 'gri')):
    adlar = list(renkler); out = []
    for i in range(len(adlar)):
        for j in range(i + 1, len(adlar)):
            out.append((adlar[i], adlar[j], {t: round(de(renkler[adlar[i]], renkler[adlar[j]], t), 1) for t in turler}))
    return out
def harita_cakisma(cmap, renkler, n=120, esik=10.0):
    from matplotlib.colors import to_hex
    orn = [sim_lab(to_hex(cmap(t)), 'norm') for t in np.linspace(0, 1, n)]
    D = np.array([[de00(a, sim_lab(h, 'norm')) for h in renkler.values()] for a in orn])
    return {k: (round(float(D[:, i].min()), 1), round(float((D[:, i] < esik).mean()), 2)) for i, k in enumerate(renkler)}
