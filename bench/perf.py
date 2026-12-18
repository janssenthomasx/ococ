#!/usr/bin/env python3
"""ococ 0.1.18 vs official opencode v2.5.1, same machine/method.
Usage: python3 bench/perf.py [ours_dir] [official]
ours_dir contains opencode+sqrequest release binaries.
Measures size, disk after cold run, startup/models time+RSS, TUI idle RSS+first frame.
Long-session peak: see docs/LOWMEM-512M.md (ococ only; no same-method official run).
"""
import os, pty, select, shutil, statistics, subprocess, sys, tempfile, time

OURS_DIR = sys.argv[1] if len(sys.argv) > 1 else "/tmp/rel18/package/bin"
OFFICIAL = sys.argv[2] if len(sys.argv) > 2 else os.path.expanduser("~/.opencode/bin/opencode")
OURS = os.path.join(OURS_DIR, "opencode")

def run_once(argv, env):
    devnull = os.open(os.devnull, os.O_WRONLY)
    start = time.perf_counter()
    pid = os.fork()
    if pid == 0:
        os.dup2(devnull, 1); os.dup2(devnull, 2)
        os.execve(argv[0], argv, env)
    _, status, ru = os.wait4(pid, 0)
    el = time.perf_counter() - start
    os.close(devnull)
    return el * 1000, ru.ru_maxrss / 1024, os.WEXITSTATUS(status) if os.WIFEXITED(status) else -1

def measure(binary, args, env, runs=11):
    for _ in range(2): run_once([binary] + args, env)
    ts, rss = [], []
    for _ in range(runs):
        t, r, code = run_once([binary] + args, env)
        ts.append(t); rss.append(r)
    return statistics.median(ts), min(ts), statistics.median(rss)

def du(path):
    total = 0
    for root, _, files in os.walk(path):
        for f in files:
            try: total += os.path.getsize(os.path.join(root, f))
            except OSError: pass
    return total

def fresh_env():
    home = tempfile.mkdtemp(prefix="bench-home-")
    env = dict(os.environ, HOME=home, TERM="xterm-256color")
    return home, env

def tree_rss(pid):
    total = 0
    for p in os.listdir("/proc"):
        if not p.isdigit(): continue
        try:
            with open(f"/proc/{p}/stat") as f: parts = f.read().split()
            ppid = int(parts[3])
            # walk up
            cur, ok = int(p), False
            for _ in range(6):
                if cur == pid: ok = True; break
                with open(f"/proc/{cur}/stat") as f: cur = int(f.read().split()[3])
                if cur <= 1: break
            if ok or int(p) == pid:
                with open(f"/proc/{p}/status") as f:
                    for line in f:
                        if line.startswith("VmRSS:"):
                            total += int(line.split()[1]) / 1024
        except Exception: pass
    return total

def tui_idle(binary, env, secs=5):
    pid, fd = pty.fork()
    if pid == 0:
        os.chdir(tempfile.mkdtemp(prefix="bench-cwd-"))
        os.execve(binary, [binary], env)
    import fcntl, termios, struct
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 160, 0, 0))
    start = time.perf_counter(); first = None; peak = 0; buf = b""
    while time.perf_counter() - start < secs:
        r, _, _ = select.select([fd], [], [], 0.1)
        if r:
            try: data = os.read(fd, 65536)
            except OSError: break
            if data and first is None: first = (time.perf_counter() - start) * 1000
            buf += data
        peak = max(peak, tree_rss(pid))
    idle = tree_rss(pid)
    try: os.write(fd, b"\x03")
    except OSError: pass
    time.sleep(0.5)
    try: os.kill(pid, 9)
    except OSError: pass
    try: os.waitpid(pid, 0)
    except OSError: pass
    return first, idle, peak, len(buf)

print(f"date {time.strftime('%Y-%m-%d %H:%M %Z')} kernel {os.uname().release} cpus {os.cpu_count()}")
for name, path in [("ococ opencode", OURS), ("ococ sqrequest", os.path.join(OURS_DIR, "sqrequest")),
                   ("official opencode", OFFICIAL)]:
    print(f"size {name}: {os.path.getsize(path)} B ({os.path.getsize(path)/1048576:.2f} MiB)")
print(f"size ococ total: {(os.path.getsize(OURS)+os.path.getsize(os.path.join(OURS_DIR,'sqrequest')))/1048576:.2f} MiB")
print(f"install dir official ~/.opencode: {du(os.path.expanduser('~/.opencode'))/1048576:.1f} MiB")

for name, binary in [("ococ", OURS), ("official", OFFICIAL)]:
    home, env = fresh_env()
    for args in (["--version"], ["--help"]):
        med, lo, rss = measure(binary, args, env)
        print(f"{name} {' '.join(args)}: median {med:.1f} ms min {lo:.1f} ms peakRSS {rss:.1f} MiB")
    shutil.rmtree(home, ignore_errors=True)

for name, binary in [("ococ", OURS), ("official", OFFICIAL)]:
    home, env = fresh_env()
    t, r, code = run_once([binary, "models"], env)
    disk = du(home)
    med, lo, rss = measure(binary, ["models"], env, runs=5)
    print(f"{name} models cold: {t:.0f} ms peakRSS {r:.1f} MiB exit {code}; hot median {med:.0f} ms min {lo:.0f} ms peakRSS {rss:.1f} MiB; home disk after: {disk/1048576:.2f} MiB")
    shutil.rmtree(home, ignore_errors=True)

for name, binary in [("ococ", OURS), ("official", OFFICIAL)]:
    home, env = fresh_env()
    first, idle, peak, nbytes = tui_idle(binary, env)
    print(f"{name} TUI: first-output {first:.0f} ms idleRSS {idle:.1f} MiB peakRSS {peak:.1f} MiB output {nbytes} B home disk {du(home)/1048576:.2f} MiB")
    shutil.rmtree(home, ignore_errors=True)
