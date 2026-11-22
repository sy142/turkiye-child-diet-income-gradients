import sys, os, copy
from fontTools.ttLib import TTFont
from fontTools.varLib import instancer
S=sys.argv[1]; out=os.path.join(S,'fonts_static')
def adlandir(f, aile, stil):
    n=f['name']
    for rec in list(n.names):
        if rec.nameID in (1,2,3,4,6,16,17,21,22,25): n.removeNames(nameID=rec.nameID)
    ps=(aile+'-'+stil).replace(' ','')
    for pid,eid,lid in ((3,1,0x409),):
        n.setName(aile,1,pid,eid,lid); n.setName(stil,2,pid,eid,lid)
        n.setName(f"{aile} {stil}",4,pid,eid,lid); n.setName(ps,6,pid,eid,lid); n.setName(ps+';test',3,pid,eid,lid)
    for t in ('STAT',):
        if t in f: del f[t]
def tnum_dondur(f):
    if 'GSUB' not in f: return 0
    g=f['GSUB'].table; cm=f.getBestCmap(); cnt=0
    idx=[i for i,fr in enumerate(g.FeatureList.FeatureRecord) if fr.FeatureTag=='tnum']
    lk=set()
    for i in idx: lk.update(g.FeatureList.FeatureRecord[i].Feature.LookupListIndex)
    mapping={}
    for li in lk:
        L=g.LookupList.Lookup[li]
        for st in L.SubTable:
            if L.LookupType==7: st=st.ExtSubTable
            if hasattr(st,'mapping'): mapping.update(st.mapping)
    for tbl in f['cmap'].tables:
        for cp,gn in list(tbl.cmap.items()):
            if 0x30<=cp<=0x39 and gn in mapping: tbl.cmap[cp]=mapping[gn]; cnt+=1
    return cnt
isler=[
 ('fonts_dl/RadioCanada%5Bwdth%2Cwght%5D.ttf','Radio Canada Fig',[('Regular',dict(wght=400,wdth=100)),('Bold',dict(wght=650,wdth=100))],False),
 ('fonts_dl/RadioCanada%5Bwdth%2Cwght%5D.ttf','Radio Canada Fig Cond',[('Regular',dict(wght=400,wdth=85))],False),
 ('fonts_dl2/RobotoFlex%5BGRAD%2CXOPQ%2CXTRA%2CYOPQ%2CYTAS%2CYTDE%2CYTFI%2CYTLC%2CYTUC%2Copsz%2Cslnt%2Cwdth%2Cwght%5D.ttf','Roboto Flex Fig',[('Regular',dict(opsz=8,wght=400,GRAD=0,wdth=100,slnt=0)),('Bold',dict(opsz=11,wght=680,GRAD=0,wdth=100,slnt=0))],False),
 ('fonts_dl2/RobotoFlex%5BGRAD%2CXOPQ%2CXTRA%2CYOPQ%2CYTAS%2CYTDE%2CYTFI%2CYTLC%2CYTUC%2Copsz%2Cslnt%2Cwdth%2Cwght%5D.ttf','Roboto Flex Fig Cond',[('Regular',dict(opsz=8,wght=400,GRAD=0,wdth=85,slnt=0))],False),
 ('fonts_dl2/SofiaSans%5Bwght%5D.ttf','Sofia Sans Fig',[('Regular',dict(wght=420)),('Bold',dict(wght=700))],True),
 ('fonts_dl2/SofiaSansSemiCondensed%5Bwght%5D.ttf','Sofia Sans Fig SemiCond',[('Regular',dict(wght=420))],True),
 ('fonts_dl/Inter%5Bopsz%2Cwght%5D.ttf','Inter Fig',[('Regular',dict(opsz=14,wght=400)),('Bold',dict(opsz=14,wght=650))],True),
]
for src,aile,stiller,tn in isler:
    for stil,loc in stiller:
        f=TTFont(os.path.join(S,src))
        g=instancer.instantiateVariableFont(f,loc)
        c=tnum_dondur(g) if tn else 0
        adlandir(g,aile,stil)
        if stil=='Bold': g['OS/2'].usWeightClass=700; g['OS/2'].fsSelection=(g['OS/2'].fsSelection|0x20)&~0x40; g['head'].macStyle|=1
        else: g['OS/2'].usWeightClass=400
        p=os.path.join(out,(aile+'-'+stil).replace(' ','')+'.ttf'); g.save(p)
        cm=g.getBestCmap(); w=[g['hmtx'][cm[ord(ch)]][0] for ch in '0123456789']
        print(os.path.basename(p), 'tnum_remap',c,'tabular',len(set(w))==1, 'lambda', 0x3bb in cm)
