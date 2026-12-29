"""Put the place of its entry into the header of each thunk of a program.

Prototype only. The compiler writes a mark and the number of the info table
into the high half of the tag word of a thunk. This script replaces them with
the distance from aihc_program_infos to the entry of the thunk. It reads and
writes linux-amd64 programs.

Usage: patch-thunk-entries.py INPUT OUTPUT
"""
import sys,struct,re,subprocess,collections
b=bytearray(open(sys.argv[1],'rb').read())
sh=[(m[1],int(m[2],16),int(m[3],16),int(m[4],16),m[5]) for m in re.finditer(r'\] (\S+)\s+(?:PROGBITS|NOBITS)\s+(\S+) (\S+) (\S+) \S+\s+(\S*)',subprocess.run(['readelf','-SW',sys.argv[1]],capture_output=True,text=True).stdout)]
off=lambda a:next(o+a-v for _,v,o,z,_ in sh if v<=a<v+z and v)
q=lambda a:struct.unpack_from('<Q',b,off(a))[0]
base=next(int(l.split()[0],16) for l in subprocess.run(['nm',sys.argv[1]],capture_output=True,text=True).stdout.splitlines() if l.endswith(' aihc_program_infos'))
n=q(base); c=collections.Counter(); D={}
text=[(v,v+z) for _,v,o,z,f in sh if 'X' in f]
for name,v,o,z,f in sh:
    if not v or name in('.bss',) or 'A' not in f: continue
    i=b.find(b'\x5a',o)
    while 0<=i<o+z:
        p=i-7
        if p>=o:
            lo,hi=struct.unpack_from('<II',b,p); k=hi&0xffffff
            if 0<k<=n and lo&0x37==0x24 and lo>>15==k:
                if k not in D:
                    e=q(q(base+8*k)); assert any(s<=e<t for s,t in text),(k,hex(e)); D[k]=e-base
                struct.pack_into('<i',b,p+4,D[k]); c[name]+=1
        i=b.find(b'\x5a',i+1)
open(sys.argv[2],'wb').write(b); print('tables',n,'thunks',len(D),'patched',dict(c))
