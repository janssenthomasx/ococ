#!/usr/bin/env python3
"""Stability checklist runner (2026-12-19, after the 0.1.26-0.1.45
regressions). Exercises the real binary against a local mock
OpenAI-compatible provider: headless tool loop (echo / python syntax
check / sleep / curl download / 200k-line flood / daemon left writing
output). TUI, old-cache HOME and ctrl+b background checks are manual
tmux steps documented in docs/STABCHECK.md.

Usage: python3 bench/stabcheck.py <path-to-occ> [sqrequest-dir]
Exit code 0 only if every case settles with DONE-OK inside timeout.
"""
import json, os, re, subprocess, sys, tempfile, threading
from http.server import BaseHTTPRequestHandler, HTTPServer

class Mock(BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def do_GET(self):
        body = b'{"object":"list","data":[{"id":"mock-1","object":"model"}]}'
        self.send_response(200)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers(); self.wfile.write(body)
    def do_POST(self):
        raw = self.rfile.read(int(self.headers.get('Content-Length', 0)))
        try: req = json.loads(raw)
        except Exception: req = {}
        msgs = req.get('messages', [])
        last_tool = bool(msgs) and msgs[-1].get('role') == 'tool'
        user = next((m.get('content', '') for m in reversed(msgs)
                     if m.get('role') == 'user'), '')
        if isinstance(user, list):
            user = ' '.join(str(p.get('text', '')) for p in user
                            if isinstance(p, dict))
        m = re.search(r'CMD:(.*)', user or '', re.S)
        def chunk(delta, finish=None):
            return ('data: ' + json.dumps({
                "id": "chatcmpl-1", "object": "chat.completion.chunk",
                "created": 1, "model": "mock-1",
                "choices": [{"index": 0, "delta": delta,
                             "finish_reason": finish}]}) + '\n\n')
        self.send_response(200)
        self.send_header('Content-Type', 'text/event-stream')
        self.end_headers()
        if m and not last_tool:
            args = json.dumps({"command": m.group(1).strip()})
            self.wfile.write(chunk({"role": "assistant", "tool_calls": [
                {"index": 0, "id": "call_1", "type": "function",
                 "function": {"name": "shell", "arguments": ""}}]}).encode())
            self.wfile.write(chunk({"tool_calls": [
                {"index": 0, "function": {"arguments": args}}]}).encode())
            self.wfile.write(chunk({}, "tool_calls").encode())
        else:
            txt = "DONE-OK" if last_tool else "hello from mock"
            self.wfile.write(chunk({"role": "assistant",
                                    "content": txt}).encode())
            self.wfile.write(chunk({}, "stop").encode())
        self.wfile.write(b'data: [DONE]\n\n')

CASES = [
    ("echo", "echo hello-stab", 40),
    ("python-syntax", "python3 -c 'import ast; ast.parse(\"x=1\")'; echo ok", 40),
    ("sleep5", "sleep 5; echo slept", 40),
    ("curl-download", "curl -s https://example.com -o /tmp/stab-ex.html && wc -c < /tmp/stab-ex.html", 60),
    ("flood-200k", "seq 1 200000", 60),
    ("daemon-writing", "(while true; do echo tick; sleep 0.2; done &); echo started", 40),
]

def main():
    occ_src = os.path.abspath(sys.argv[1])
    # sqrequest is discovered beside the executable; stage both in a
    # temp bin dir so a bare _build path works too.
    # /tmp is a small tmpfs on the dev box and fills with release
    # artifacts; keep scratch under the cwd unless overridden.
    scratch = os.environ.get('STABCHECK_TMP') or os.path.join(
        os.getcwd(), '.stabcheck-tmp')
    os.makedirs(scratch, exist_ok=True)
    bindir = tempfile.mkdtemp(prefix='stab-bin-', dir=scratch)
    occ = os.path.join(bindir, 'occ')
    os.symlink(occ_src, occ)
    for cand in [os.path.join(os.path.dirname(occ_src), 'sqrequest'),
                 os.path.join(os.path.dirname(occ_src), '..', 'sqrequest',
                              'sqrequest.exe')]:
        if os.path.exists(cand):
            dst = os.path.join(bindir, 'sqrequest')
            with open(cand, 'rb') as a, open(dst, 'wb') as b:
                b.write(a.read())
            os.chmod(dst, 0o755)
            break
    server = HTTPServer(('127.0.0.1', 0), Mock)
    port = server.server_address[1]
    threading.Thread(target=server.serve_forever, daemon=True).start()
    home = tempfile.mkdtemp(prefix='stab-home-', dir=scratch)
    proj = tempfile.mkdtemp(prefix='stab-proj-', dir=scratch)
    cfgdir = os.path.join(home, '.config', 'opencode')
    os.makedirs(cfgdir)
    with open(os.path.join(cfgdir, 'opencode.json'), 'w') as f:
        json.dump({"model": "mock/mock-1",
                   "provider": {"mock": {
                       "npm": "@ai-sdk/openai-compatible", "name": "Mock",
                       "options": {"baseURL": f"http://127.0.0.1:{port}/v1",
                                   "apiKey": "test"},
                       "models": {"mock-1": {"name": "Mock 1", "limit":
                                   {"context": 200000, "output": 32000}}}}},
                   "permission": {"shell": "allow", "bash": "allow"}}, f)
    subprocess.run(['git', 'init', '-q', proj], check=False)
    env = dict(os.environ, HOME=home, TMPDIR=scratch)
    failed = 0
    for name, cmd, timeout in CASES:
        try:
            r = subprocess.run([occ, 'run', '-m', 'mock/mock-1', f'CMD:{cmd}'],
                               cwd=proj, env=env, timeout=timeout,
                               capture_output=True, text=True)
            ok = r.returncode == 0 and 'DONE-OK' in r.stdout
            print(f"{'PASS' if ok else 'FAIL'} {name} exit={r.returncode}")
            if not ok:
                print('  stdout:', r.stdout[-300:])
                print('  stderr:', r.stderr[-300:])
            failed += 0 if ok else 1
        except subprocess.TimeoutExpired:
            print(f"FAIL {name} TIMEOUT>{timeout}s (turn did not settle)")
            failed += 1
    # kill any daemon the daemon-writing case left behind
    subprocess.run(['pkill', '-f', 'sleep 0.2'], check=False)
    print('stabcheck:', 'ALL PASS' if failed == 0 else f'{failed} FAILED')
    return 1 if failed else 0

if __name__ == '__main__':
    sys.exit(main())
