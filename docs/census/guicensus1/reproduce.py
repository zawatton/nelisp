import shutil, os, subprocess as sp, time, re, json, resource, sys
from pathlib import Path
resource.setrlimit(resource.RLIMIT_AS,(8388608*1024,8388608*1024))
root=Path(__file__).resolve().parents[3]; out=root/'.lane-tmp/guicensus1-replay'
for p in [out,out/'home',out/'tmp']:p.mkdir(parents=True,exist_ok=True)
shutil.copyfile(Path(__file__).with_name('probe.el'),out/'mode-driver.el')
(out/'fixture.el').write_text(''.join('(setq census-value (+ 1 2)) ;; line %04d\n'%i for i in range(2000)))
(out/'fixture.org').write_text(''.join(('* TODO Heading %04d :census:\n' if i%10==0 else 'Synthetic *bold* /italic/ [[https://example.invalid][link]] line %04d\n')%i for i in range(2000)))
number=next(n for n in range(94,99) if not Path('/tmp/.X%d-lock'%n).exists() and not Path('/tmp/.X11-unix/X%d'%n).exists())
display=':'+str(number)
env=dict(os.environ,DISPLAY=display,HOME=str(out/'home'),TMPDIR=str(out/'tmp'),GSETTINGS_BACKEND='memory',GDK_BACKEND='x11',CENSUS_DIR=str(out),NELISP_HOME=str(root))
def run(args): return sp.run(args,env=env,stdout=sp.PIPE,stderr=sp.PIPE,timeout=10,text=True)
def waitfor(fn,timeout=120):
 end=time.monotonic()+timeout
 while time.monotonic()<end:
  x=fn()
  if x:return x
  time.sleep(.001)
 raise TimeoutError('wait')
xlog=open(out/'xvfb-run.log','w')
x=sp.Popen(['taskset','-c','26','Xvfb',display,'-screen','0','1024x768x24','-nolisten','tcp','-extension','GLX'],stdout=xlog,stderr=xlog,env=env)
results=[]
try:
 waitfor(lambda: x.poll() is None and run(['xdpyinfo']).returncode==0,10)
 if x.poll() is not None: raise RuntimeError('private Xvfb exited')
 for mode in ['gnu','plain','trace','profile','ffi']:
  logpath=out/('paired-'+mode+'.log'); tracepath=out/('paired-'+mode+'.trace'); tracepath.write_text('')
  e=env.copy(); eventpath=out/('paired-'+mode+'.events'); eventpath.write_text(''); e['CENSUS_EVENTS']=str(eventpath)
  if mode=='ffi': e['CENSUS_FFI']='1'
  if mode=='trace': e.update(NELISP_REDISPLAY_TRACE=str(tracepath),NELISP_GUI_TIMING='1')
  if mode=='gnu': args=['emacs','-Q','--geometry','100x38','-l',str(out/'mode-driver.el')]
  else:
   form="(progn (nemacs-runtime-dump-reinit) (setq nemacs-main-options (list :frontend 'xcb :driver 'nelisp :no-banner t :init-file-user nil :inhibit-startup-screen t :command-line (list \"-Q\" \"-l\" (expand-file-name \"mode-driver.el\" (getenv \"CENSUS_DIR\"))))) (nemacs-main))"
   args=[str(root/'target/nelisp'),'--cold-load-from',str(root/'build/nemacs-runtime.dump'),'--eval',form]
  with logpath.open('w') as log:
   proc=sp.Popen(['taskset','-c','24',*args],stdout=log,stderr=log,env=e)
   def text():return eventpath.read_text(errors='replace')
   def key(k,marker):
    offset=len(text()); st=time.perf_counter_ns()
    z=run(['xdotool','key','--clearmodifiers','--delay','0',k])
    if z.returncode:raise RuntimeError(z.stderr)
    v=waitfor(lambda: re.search(marker,text()[offset:]),120)
    return v,(time.perf_counter_ns()-st)/1e6
   try:
    waitfor(lambda:'CENSUS-LOADED' in text() or proc.poll() is not None)
    if proc.poll() is not None:raise RuntimeError(logpath.read_text(errors='replace')[-1500:])
    time.sleep(2)
    ids=run(['xdotool','search','--onlyvisible','--name','.*']).stdout.split()
    wid=ids[-1];run(['xdotool','windowfocus','--sync',wid])
    for scenario in ['insert-elisp','insert-org','next-line','scroll-up','jump-end','jump-start','split-other','japanese','mode-line']:
     (out/'current.el').write_text('(setq census-scenario "'+scenario+'")')
     key('F7',r'CENSUS-SETUP[^\n]*')
     for i in range(3):
      if scenario.startswith('jump-'):key('F5',r'CENSUS-PREP')
      key('F6',r'CENSUS-KEY[^\n]*')
     if mode=='profile':key('F8',r'CENSUS-PROF-START')
     for i in range(15):
      if scenario.startswith('jump-'):key('F5',r'CENSUS-PREP')
      m,ext=key('F6',r'CENSUS-KEY[^\n]*')
      results.append(dict(mode=mode,scenario=scenario,index=i,fields=m.group(0),external_ms=ext))
      time.sleep(.03)
     if mode=='profile':key('F9',r'CENSUS-PROF-STOP')
     (out/'final-measurements.json').write_text(json.dumps(results,indent=2))
     print(mode,scenario,'15 done',flush=True)
   finally:
    proc.terminate()
    try:proc.wait(timeout=5)
    except sp.TimeoutExpired:proc.kill();proc.wait()
finally:
 x.terminate();x.wait(timeout=5)
