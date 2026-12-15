import os,sys,time,pathlib,subprocess,socket,statistics,signal,select
from pathlib import Path
root=Path(__file__).resolve().parent
clock=time.perf_counter
def encode(x):
    if isinstance(x,str):return str(len(x)).encode()+b':'+x.encode()
    return b'd'+b''.join(encode(k)+encode(x[k]) for k in sorted(x))+b'e'
def dec(f,c=None):
    if c is None:c=f.read(1)
    if not c:raise EOFError
    if c in (b'd',b'l'):
        result={} if c==b'd' else []
        while (a:=f.read(1))!=b'e':
            v=dec(f,a)
            if c==b'd':result[v]=dec(f)
            else:result.append(v)
        return result
    if c==b'i':return int(f.read(1)+b''.join(iter(lambda:f.read(1),b'e')))
    size=int(c+b''.join(iter(lambda:f.read(1),b':')))
    return f.read(size).decode()
def evaluate(code):
    start=clock()
    s.sendall(encode(dict(op='eval',code=code,id='1')))
    vals=[]
    while True:
        v=dec(f)
        if 'err' in v or 'ex' in v or 'eval-error' in v.get('status',[]):raise ValueError(v)
        if 'value' in v:vals.append(v['value'])
        if 'done' in v.get('status',[]):break
    return (clock()-start)*1000,vals
def mk(n,i):
    return '(ns demo)\n'+''.join(f'(defn f{k} [x] (let [y (+ x {k})] (if (odd? y) (inc y) (dec y))))\n' for k in range(n))+f'(defn current [] {i})\n'
def stat(tag,samples):
    print(label,tag,len(samples),round(statistics.median(samples),2),'ms', 'range',round(min(samples),2),round(max(samples),2),flush=True)
def stop(p):
    if p.poll() is None:p.send_signal(signal.SIGTERM)
    try:p.wait(3)
    except subprocess.TimeoutExpired:p.kill();p.wait()
for label in sys.argv[1:]:
    exe=root/label
    d=root/('inter-'+label); (d/'src').mkdir(exist_ok=True,parents=True)
    (d/'deps.edn').write_text('{:paths ["src"]}')
    ns=d/'src/demo.clj'
    ns.write_text(mk(40,0))
    env=dict(os.environ,JOLT_NO_USER_DEPS='1',JOLT_CACHE_DIR=str(d/'cache'))
    port=d/'.nrepl-port'
    if port.exists():port.unlink()
    t=clock()
    log=open(d/'server.log','w')
    p=subprocess.Popen([exe,'nrepl-server','0'],cwd=d,env=env,stdout=log,stderr=log)
    try:
        while not (port.exists() and port.read_text().strip()):
            if p.poll()!=None or clock()-t>8:raise ValueError((d/'server.log').read_text())
            time.sleep(.005)
        s=socket.create_connection(('127.0.0.1',int(port.read_text())),timeout=30)
        s.setsockopt(socket.IPPROTO_TCP,socket.TCP_NODELAY,1)
        f=s.makefile('rb')
        print(label,'first eval',evaluate('(+ 1 2)'), 'startup',round((clock()-t)*1000,2),flush=True)
        for name,gen in [('value',lambda i:f'(+ 1 {i})'),('defn',lambda i:f'(do (defn demo-eval [x] (reduce + (map inc (range x)))) (demo-eval {i+10}))')]:
            samples=[]
            for i in range(32):
                ms,vals=evaluate(gen(i))
                assert vals[-1]==str(i+1 if name=='value' else (i+10)*(i+11)//2),vals
                if i>=2:samples.append(ms)
            stat('nrepl-'+name,samples)
        for n in [40,400]:
            samples=[]
            for i in range(9):
                ns.write_text(mk(n,i))
                ms,vals=evaluate("(do (require 'demo :reload) ((resolve 'demo/current)))")
                assert vals[-1]==str(i),vals
                if i>=2:samples.append(ms)
            stat('nrepl-reload-'+str(n),samples)
        s.close()
    finally:stop(p);log.close()
    for n in [40,400]:
        def write(i):
            tmp=ns.with_suffix('.tmp')
            tmp.write_text(mk(n,i)+'(println "SEEN" (current)) (flush)\n(defn -main [& _] nil)\n')
            tmp.replace(ns)
        write(0)
        p=subprocess.Popen([exe,'watch','--interval','20','-m','demo'],cwd=d,env=env,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,bufsize=0)
        try:
            samples=[]
            for i in range(8):
                if i:time.sleep(.043)
                t=clock()
                if i:write(i)
                status=[]
                while True:
                    if not select.select([p.stdout],[],[],8)[0]:raise ValueError(status)
                    line=p.stdout.readline()
                    if not line:raise ValueError(status)
                    status.append(line)
                    if f'SEEN {i}'.encode() in line:break
                if i:samples.append(1000*(clock()-t))
            stat('watch-'+str(n),samples)
        finally:stop(p)
