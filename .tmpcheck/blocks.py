import struct,sys,mmap
f=open('/tmp/dl/x/sudachidict_core/resources/system.dic','rb');b=mmap.mmap(f.fileno(),0,access=mmap.ACCESS_READ)
def vi(p):
    r=s=0
    while 1:
        c=b[p];p+=1;r|=(c&127)<<s;s+=7
        if c<128:return r,p
def vs(p):
    n,p=vi(p);return b[p:p+n].decode(),p+n
p=16+8+8+8
a,p=vs(p);c,p=vs(p);print(a,c,b[p:p+12].hex(' '))
p0=p
import re
B={}
for name in ['ConnMatrix','POS','WordPointers','TrieIndex','Strings','Entries','ReferenceIdTable']:
    q=b.find(bytes([len(name)])+name.encode(),0,400)+1+len(name)
    s,q=vi(q);z,q=vi(q);B[name]=(s,z);print(name,s,z,s+z)
print('total',len(b))
def dump(n,k=160,o=0):
    s,z=B[n];c=b[s+o:s+o+k];print(n)
    for i in range(0,k,32):print(' ',i+o,c[i:i+32].hex(' ',2))
if __name__=='__main__':
    for n in B:dump(n)
    s,_=B['Strings'];print(b[s:s+400].decode('utf-16-le','replace'))
    dump('Entries',640,100000*32)
