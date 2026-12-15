from pathlib import Path
import time,subprocess,os,select,signal,statistics
root=Path(__file__).resolve().parent
for label in ['baseline','lean','memo']:
    d=root/('graph-'+label)
    (d/'src').mkdir(exist_ok=True,parents=True)
    (d/'deps.edn').write_text('{:paths ["src"]}')
    def write(i):
        f=d/'src/shared.clj'
        tmp=f.with_suffix('.tmp')
        tmp.write_text('(ns shared)\n(defmacro amount [] '+str(i)+')\n')
        tmp.replace(f)
    write(0)
    for j in range(10):
        (d/f'src/leaf{j}.clj').write_text(f'(ns leaf{j} (:require [shared]))\n'+''.join(f'(defn f{k} [x] (let [y (+ x {k})] (if (odd? y) (inc y) (dec y))))\n' for k in range(40))+'(defn result [] (shared/amount))\n')
    (d/'src/app.clj').write_text('(ns app (:require '+' '.join('leaf'+str(j) for j in range(10))+'))\n(println "SEEN" (+ '+' '.join('(leaf'+str(j)+'/result)' for j in range(10))+')) (flush)\n(defn -main [& _] nil)\n')
    env=dict(os.environ,JOLT_NO_USER_DEPS='1',JOLT_CACHE_DIR=str(d/'cache'))
    if label=='memo':env['EXPERIMENT_MEMO']='1'
    p=subprocess.Popen([root/label,'watch','--interval','20','-m','app'],env=env,cwd=d,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,bufsize=0)
    samples=[]
    try:
        for i in range(9):
            if i:time.sleep(.045)
            t=time.perf_counter()
            if i:write(i)
            log=[]
            while True:
                if not select.select([p.stdout],[],[],10)[0]:raise ValueError(log)
                line=p.stdout.readline()
                if not line:raise ValueError(log)
                log.append(line)
                if line.startswith(b'SEEN'):
                    assert int(line.split()[1])==10*i, log
                    samples.append(round(1000*(time.perf_counter()-t),1))
                    break
        print(label,'startup, edit sequence in ms',samples,'median edit',statistics.median(samples[1:]),flush=True)
    finally:
        if p.poll() is None:p.send_signal(signal.SIGTERM)
        try:p.wait(3)
        except subprocess.TimeoutExpired:p.kill();p.wait()
