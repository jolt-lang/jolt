from pathlib import Path
import os, time, statistics, subprocess,sys
root=Path(__file__).resolve().parent
clock=time.perf_counter
sci=root/'sci'
sci.mkdir(exist_ok=True)
(sci/'deps.edn').write_text('{:deps {borkdude/sci {:local/root "'+str(root/'src/vendor/sci')+'"}}}')
(sci/'check.clj').write_text("(require 'sci.core)\n(println (sci.core/eval-string \"(+ 19 23)\"))")
cpu=root/'cpu'
(cpu/'src').mkdir(parents=True,exist_ok=True)
(cpu/'deps.edn').write_text('{:paths ["src"]}')
(cpu/'src/hot.clj').write_text('''(ns hot)
(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defn kernel [] (+ (fib 32) (loop [i 0 s 0] (if (< i 2000000) (recur (inc i) (+ s i)) s))))
(defn -main [& _]
  (let [a (System/nanoTime) r (kernel) b (System/nanoTime) r2 (kernel) c (System/nanoTime)]
    (println r r2 (quot (- b a) 1000000) (quot (- c b) 1000000))))''')
for count in (40,400):
    (cpu/f'file{count}.clj').write_text(''.join(f'(defn f{k} [x] (let [y (+ x {k})] (if (odd? y) (inc y) (dec y))))\n' for k in range(count))+'(println (f2 39))\n')
def invoke(label,cache,cwd,args,envmore={}):
    opts={'one':dict(JOLT_AOT_TWO_STAGE='0'),'sync':dict(JOLT_AOT_TWO_STAGE='0',JOLT_AOT_ASYNC='0'),'notierup':dict(JOLT_TIERUP_THRESHOLD='0'),'off':dict(JOLT_AOT_CACHE='0')}
    exe=root/('baseline' if label in opts else label)
    env=dict(os.environ,JOLT_CACHE_DIR=str(cache),JOLT_NO_USER_DEPS='1',**opts.get(label,{}))
    env.update(envmore)
    t=clock()
    r=subprocess.run([exe,*args],env=env,cwd=cwd,text=True,capture_output=True,timeout=150)
    wall=clock()-t
    if r.returncode:print('FAIL',label,args,r.stdout[-300:],r.stderr[-900:],flush=True);return
    t=clock()
    while list(cache.rglob('aot-jobs-*.edn')) and clock()-t<60:time.sleep(.03)
    print(label,cwd.name,args[0],args[1][-12:],round(wall*1000,1),round((clock()-t)*1000,1),len(list(cache.rglob('*.so'))),r.stdout.strip()[-69:],flush=True)
for label in sys.argv[1:]:
    cache=root/('localcache-'+label)
    for k in range(3):
        for count in [40,400]:invoke(label,cache,cpu,['run',f'file{count}.clj'])
    for k in range(3):
        cache=root/('hotcache-'+label+str(k))
        invoke(label,cache,cpu,['run','-m','hot'])
        if k==0:
            for i in range(2):invoke(label,cache,cpu,['run','-m','hot'])
    if label=='notierup':continue
    cache=root/('scicache-'+label)
    for i in range(3 if label in ('baseline','lean') else 2):invoke(label,cache,sci,['run','check.clj'])
    if label in ('baseline','lean'):
        invoke(label,cache,sci,['run',str(root/'src/test/chez/sci-functional-test.clj')])
        invoke(label,cache,sci,['script','check.clj'])
