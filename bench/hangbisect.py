#!/usr/bin/env python3
"""7 sequential shell tool calls then text, mock provider. Usage: hangbisect.py <occ> [tui|run]"""
import json, os, subprocess, sys, tempfile, threading, time
from http.server import BaseHTTPRequestHandler, HTTPServer
CMDS=[
 "echo step1",
 "python3 -c 'import ast; ast.parse(\"x=1\"); print(\"py-ok\")'",
 "sleep 8; echo slept",
 "seq 1 50000",
 "python3 -c 'print(\"x\"*200000)'",
 "for i in $(seq 1 20); do echo compile-line-$i; sleep 0.1; done",
 "curl -s https://example.com -o dl.html && wc -c < dl.html",
]
reqs=[]
class Mock(BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_GET(self):
        b=b'{"object":"list","data":[{"id":"mock-1","object":"model"}]}'
        self.send_response(200);self.send_header('Content-Type','application/json');self.send_header('Content-Length',str(len(b)));self.end_headers();self.wfile.write(b)
    def do_POST(self):
        raw=self.rfile.read(int(self.headers.get('Content-Length',0)))
        try:req=json.loads(raw)
        except Exception:req={}
        msgs=req.get('messages',[])
        ntool=sum(1 for m in msgs if m.get('role')=='tool')
        # title generation etc: only count requests with tools offered? record all
        reqs.append((time.time(),ntool,len(msgs)))
        def chunk(delta,finish=None):
            return ('data: '+json.dumps({"id":"c1","object":"chat.completion.chunk","created":1,"model":"mock-1","choices":[{"index":0,"delta":delta,"finish_reason":finish}]})+'\n\n')
        self.send_response(200);self.send_header('Content-Type','text/event-stream');self.end_headers()
        if ntool < len(CMDS):
            args=json.dumps({"command":CMDS[ntool]})
            self.wfile.write(chunk({"role":"assistant","tool_calls":[{"index":0,"id":f"call_{ntool+1}","type":"function","function":{"name":"shell","arguments":""}}]}).encode())
            self.wfile.write(chunk({"tool_calls":[{"index":0,"function":{"arguments":args}}]}).encode())
            self.wfile.write(chunk({},"tool_calls").encode())
        else:
            self.wfile.write(chunk({"role":"assistant","content":"DONE-OK"}).encode())
            self.wfile.write(chunk({},"stop").encode())
        self.wfile.write(b'data: [DONE]\n\n');self.wfile.flush()
def main():
    occ=os.path.abspath(sys.argv[1]); mode=sys.argv[2] if len(sys.argv)>2 else 'run'
    scratch=os.path.join(os.getcwd(),'.hang-tmp');os.makedirs(scratch,exist_ok=True)
    bindir=tempfile.mkdtemp(prefix='bin-',dir=scratch)
    link=os.path.join(bindir,'occ');os.symlink(occ,link)
    for cand in [os.path.join(os.path.dirname(occ),'sqrequest'),os.path.join(os.path.dirname(occ),'..','sqrequest','sqrequest.exe')]:
        if os.path.exists(cand):
            dst=os.path.join(bindir,'sqrequest')
            open(dst,'wb').write(open(cand,'rb').read());os.chmod(dst,0o755);break
    srv=HTTPServer(('127.0.0.1',0),Mock);port=srv.server_address[1]
    threading.Thread(target=srv.serve_forever,daemon=True).start()
    home=tempfile.mkdtemp(prefix='home-',dir=scratch);proj=tempfile.mkdtemp(prefix='proj-',dir=scratch)
    cfg=os.path.join(home,'.config','opencode');os.makedirs(cfg)
    json.dump({"model":"mock/mock-1","provider":{"mock":{"npm":"@ai-sdk/openai-compatible","name":"Mock","options":{"baseURL":f"http://127.0.0.1:{port}/v1","apiKey":"test"},"models":{"mock-1":{"name":"Mock 1","limit":{"context":200000,"output":32000}}}}},"permission":{"shell":"allow","bash":"allow"}},open(os.path.join(cfg,'opencode.json'),'w'))
    subprocess.run(['git','init','-q',proj],check=False)
    env=dict(os.environ,HOME=home,TMPDIR=scratch)
    t0=time.time()
    if mode=='run':
        try:
            r=subprocess.run([link,'run','-m','mock/mock-1','compile and run'],cwd=proj,env=env,timeout=90,capture_output=True,text=True)
            print(f"run exit={r.returncode} dt={time.time()-t0:.1f} done={'DONE-OK' in r.stdout} reqs={reqs}")
            print(r.stdout[-500:]);print(r.stderr[-500:])
            return 0 if 'DONE-OK' in r.stdout else 1
        except subprocess.TimeoutExpired as e:
            print(f"run TIMEOUT dt={time.time()-t0:.1f} reqs={reqs}");print((e.stdout or b'')[-500:]);return 2
    else:
        sess=f"hang{os.getpid()}"
        subprocess.run(['tmux','kill-session','-t',sess],check=False,capture_output=True)
        cmd=f"HOME={home} TMPDIR={scratch} {link}; echo EXITED-$?; sleep 30"
        subprocess.run(['tmux','new-session','-d','-s',sess,'-x','160','-y','45','-c',proj,cmd],check=True)
        time.sleep(6)
        subprocess.run(['tmux','send-keys','-t',sess,'compile and run'])
        time.sleep(1);subprocess.run(['tmux','send-keys','-t',sess,'C-m'])
        ok=False
        for i in range(45):
            time.sleep(2)
            out=subprocess.run(['tmux','capture-pane','-t',sess,'-p'],capture_output=True,text=True).stdout
            if 'DONE-OK' in out: ok=True;break
        out=subprocess.run(['tmux','capture-pane','-t',sess,'-p'],capture_output=True,text=True).stdout
        print(f"tui ok={ok} dt={time.time()-t0:.1f} reqs={reqs}")
        print('\n'.join([l for l in out.splitlines() if l.strip()][-15:]))
        subprocess.run(['tmux','kill-session','-t',sess],check=False,capture_output=True)
        return 0 if ok else 2
if __name__=='__main__':sys.exit(main())
