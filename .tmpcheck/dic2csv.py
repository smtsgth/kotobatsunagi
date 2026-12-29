# SudachiDict 20261015 の system.dic(新形式)を、generator が読む CSV の列(3 cost,4 見出し,5-10 品詞,11 読み,12 正規化)に戻す
import struct,sys,collections
sys.path.insert(0,'/tmp/work')
from blocks import b,B
def u16(p):return struct.unpack_from('<H',b,p)[0]
def u32(p):return struct.unpack_from('<I',b,p)[0]
p,_=B['POS'];n=u16(p);p+=2;pos=[]
for _ in range(n):
    r=[]
    for _ in range(6):
        k=u16(p);r.append(b[p+2:p+2+2*k].decode('utf-16-le'));p+=2+2*k
    pos.append(r)
print(n,pos[:2],p-sum(B['POS']))
S=B['Strings'][0]
def st(v):
    l=v>>27;o=v&0x7ffffff
    if l>19:
        a=l-20;l=19+(1<<a)+(o>>(27-a) if a else 0);o=(o&((1<<(27-a))-1))<<a
    return b[S+2*o:S+2*o+2*l].decode('utf-16-le')
E0,Z=B['Entries'];p=E0+32;ent={};mis=0;ex=[]
while p<E0+Z:
    l,r,c,pid,sf,rd,nf,df,ulen,cc,bb,aa,ws,sy,ud=struct.unpack_from('<hhhHIIIIHBBBBBB',b,p)
    s=st(sf)
    if len(s.encode())!=ulen: mis+=1;ex.append((s,ulen))
    ent[(p-E0)//8]=(l,r,c,pid,s,st(rd),nf,df,ulen)
    q=p+32+4*sum(x for x in(cc,bb,aa,ws,sy) if x!=255)
    if ud: q+=2+2*u16(q)
    p=(q+7)&~7
print(len(ent),p-E0-Z,mis,ex[:5],ex[-5:])
m=sum(e[6] not in ent for e in ent.values());print('norm missing',m)
print(collections.Counter(e[0]<0 for e in ent.values()))
out=open(sys.argv[1],'w',encoding='utf8')
for i,(l,r,c,pid,s,rd,nf,df,ul) in ent.items():
    if ul==0:continue  # 正規化の先を指すためだけの項目。元の CSV にはない
    row=[s,str(l),str(r),str(c),s,*pos[pid],rd,ent[nf][4],str(i)]
    if any(',' in x or '\n' in x for x in row):continue
    out.write(','.join(row)+'\n')
