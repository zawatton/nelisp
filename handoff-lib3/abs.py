import struct,collections
b=open('target/nelisp','rb').read()
def scan(off,size,va,step):
    c=collections.Counter();ex=[]
    for i in range(0,size-7,step):
        v=struct.unpack_from('<Q',b,off+i)[0]
        if 0x401000<=v<0x3f91370: c[(v>=0x2654240)+(v>=0x31e5000)]+=1; ex.append((hex(va+i),hex(v)))
    return c,ex
for n,o,s,v,st in (('rodata',0x2254240,0xb909ea,0x2654240,8),('data',0x2de5350,0x2000,0x31e5350,8)):
    c,ex=scan(o,s,v,st);print(n,c,ex[:5],ex[-5:])
