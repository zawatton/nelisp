export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
export S=/tmp/claude-0/s/034577748738/scratchpad R=/home/user/nelisp
export BIN=$R/target/nelisp-dynamic DUMP=$R/build/new/nemacs-runtime.dump
cmpfill(){ python3 - "$1" "$2" "${3:-12}" <<'P'
import sys,collections
a=open(sys.argv[1],'rb').read().rstrip(b'\n').split(b'\n');b=open(sys.argv[2],'rb').read().rstrip(b'\n').split(b'\n')
n=0;c=collections.Counter()
for i,(x,y) in enumerate(zip(a,b)):
    if x!=y:
        n+=1; c[b' '.join(x.split(b' ')[:2]).decode('utf8','replace')]+=1
        if n<=int(sys.argv[3]): print(i+1,'G',x[:300].decode('utf8','replace'));print(i+1,'N',y[:300].decode('utf8','replace'))
print('diff',n,len(a),len(b),dict(c))
P
}
