# x.py 'send' 'expect' [timeout] ... ; triples; \r \e ^X escapes in send
import sys,socket,json,os,re
def esc(t): 
    t=t.replace('\\r','\r').replace('\\e','\x1b').replace('\\n','\n')
    return re.sub(r'\\\^(.)',lambda m:chr(ord(m[1])&31),t)
for line in sys.stdin.read().splitlines():
    if not line.strip(): continue
    a=[x for x in line.split(' ~ ')]+['20']; i=0
    s=socket.socket(socket.AF_UNIX); s.connect(os.path.expanduser('~/rabbit-its/sock'))
    s.sendall((json.dumps({'send':esc(a[i]),'expect':a[i+1],'timeout':float(a[i+2])})+'\n').encode())
    r=json.loads(s.makefile().read()); o=r['out'].replace('\r','').replace('\0','').replace('\x7f','')
    print(o[-6000:],'' if r['ok'] else '\n*** TIMEOUT waiting for '+a[i+1])
    if not r['ok']: sys.exit(1)
