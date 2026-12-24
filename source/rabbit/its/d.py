# pty daemon: owns simh, answers {"send":..., "expect":regex, "timeout":s} on a unix socket
import os,pty,socket,json,re,time,select,threading,sys
H=os.path.expanduser('~/rabbit-its'); SOCK=H+'/sock'
if os.path.exists(SOCK): os.unlink(SOCK)
pid,fd=pty.fork()
if pid==0:
    os.chdir(H+'/its'); os.execv('tools/simh/BIN/pdp10',['pdp10',H+'/boot'])
buf=b''; lock=threading.Lock(); log=open(H+'/console.log','ab',0)
def rd():
    global buf
    while True:
        try: d=os.read(fd,4096)
        except OSError: os._exit(0)
        log.write(d)
        with lock: buf+=d
threading.Thread(target=rd,daemon=True).start()
s=socket.socket(socket.AF_UNIX); s.bind(SOCK); s.listen(5); pos=0
while True:
    c,_=s.accept(); r=json.loads(c.makefile().readline()); 
    start=len(buf)
    for ch in r.get('send','').encode('latin1'):
        n=len(buf); os.write(fd,bytes([ch])); t=time.time()
        while len(buf)==n and time.time()-t<.4: time.sleep(.002)
        time.sleep(.004)
    end=time.time()+r.get('timeout',20); ok=False
    while time.time()<end:
        if re.search(r['expect'].encode('latin1'),buf[start:]): ok=True;break
        time.sleep(.05)
    time.sleep(r.get('settle',.3))
    c.sendall(json.dumps({'ok':ok,'out':buf[start:].decode('latin1')}).encode()); c.close()
