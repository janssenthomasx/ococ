#!/usr/bin/env python3
"""AK2 cli oracle build driver.

Assembles the oracle work dir: real lib closure files + stub overlays
from sla/crates/cli/tests/oracle_src/ + deterministic message patch,
compiles in ocamldep order, reports first error.

Usage:
  build_oracle.py            # assemble + compile, report first error
  build_oracle.py genstub M  # generate stub for module M (file base name, e.g. acp)
                             # from ocamlc -i on the real file (deps must compile)
"""
import os, re, shutil, subprocess, sys

REPO = os.environ.get('AK2_REPO', os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))))
EV = os.environ.get('AK2_EV', os.path.expanduser('~/workspace/goals/goal/hidden_files/ococ-port-ak2-evidence'))
WORK = os.path.join(EV, 'oracle-work')
ORACLE_SRC = os.path.join(REPO, 'sla/crates/cli/tests/oracle_src')
TC = os.environ.get('OCAML_TC', os.path.expanduser('~/workspace/toolchain-ocaml-4.14.1/root/usr'))
# hark sla-size: OCaml 5.3 (system) variant of the AK2 driver: `effect` (a keyword
# since 5.3) is renamed outside string literals, unix externals use caml_unix_*,
# and unix/threads/str come from their 5.x subdirectories.
OCAMLC = os.environ.get('OCAMLC', 'ocamlc.opt')
OCAMLDEP = os.environ.get('OCAMLDEP', 'ocamldep')
ENV = dict(os.environ)
LIBDIRS = ['-I', '+unix', '-I', '+threads', '-I', '+str']

CLOSURE = [l.strip() for l in open(os.path.join(REPO, 'sla/crates/cli/tests/cli_closure.txt')) if l.strip()]

def stubbed():
    out = set()
    if os.path.isdir(ORACLE_SRC):
        for f in os.listdir(ORACLE_SRC):
            if f.endswith('.ml'):
                out.add(f[:-3])
    return out

def patch_message(src):
    # deterministic clock + identifier randomness via Cliscript
    src = src.replace(
        'module Identifier = struct',
        'let scripted_tick () = Cliscript.tick ()\n'
        'let scripted_rand_int bound = Cliscript.rand_int bound\n\n'
        'module Identifier = struct', 1)
    src = src.replace('let () = Random.self_init ()', 'let () = ()')
    src = src.replace(
        'Int64.of_float (Unix.gettimeofday () *. 1000.)',
        'scripted_tick ()')
    src = src.replace('chars.[Random.int 62]', 'chars.[scripted_rand_int 62]')
    return src

def patch_cli(src):
    # deterministic log timestamp + run id via Cliscript
    src = src.replace(
        'let log_timestamp () =\n  let now = Unix.gettimeofday () in\n  let tm = Unix.gmtime now in\n  let ms = int_of_float ((now -. floor now) *. 1000.) in',
        'let log_timestamp () =\n  let now = Int64.to_float (Cliscript.tick ()) /. 1000. in\n  let tm = Unix.gmtime now in\n  let ms = int_of_float ((now -. floor now) *. 1000.) in')
    src = src.replace(
        'int_of_float (Unix.gettimeofday () *. 1000.) lxor Unix.getpid ()',
        'Int64.to_int (Cliscript.tick ()) lxor 4242')
    src = src.replace('~euid:(Unix.geteuid ())', '~euid:1000')
    return src

def assemble():
    if os.path.isdir(WORK):
        shutil.rmtree(WORK)
    os.makedirs(WORK)
    stubs = stubbed()
    for base in CLOSURE:
        if base in stubs:
            continue
        src = open(os.path.join(REPO, 'lib', base + '.ml')).read()
        if base == 'message':
            src = patch_message(src)
        if base == 'cli':
            src = patch_cli(src)
        if base == 'catalog_fetch':
            src = src.replace(
                'let now_ms () = Unix.gettimeofday () *. 1000.',
                'let now_ms () = Int64.to_float (Cliscript.tick ())')
            src = src.replace(
                'let tm = Unix.gmtime (Unix.gettimeofday ()) in',
                'let tm = Unix.gmtime (Int64.to_float (Cliscript.tick ()) /. 1000.) in')
        if base == 'models_catalog':
            src = src.replace(
                'let utc_day () = utc_day_of_ms (Unix.gettimeofday () *. 1000.)',
                'let utc_day () = utc_day_of_ms (Int64.to_float (Cliscript.tick ()))')
        open(os.path.join(WORK, base + '.ml'), 'w').write(src)
    for base in stubs:
        shutil.copy(os.path.join(ORACLE_SRC, base + '.ml'), os.path.join(WORK, base + '.ml'))
    # oracle driver + cases
    for f in ['cli_oracle.ml', 'oracle_cases.ml']:
        p = os.path.join(REPO, 'sla/crates/cli/tests', f)
        if os.path.exists(p):
            shutil.copy(p, os.path.join(WORK, f))
    mls = [os.path.join(WORK, f) for f in os.listdir(WORK) if f.endswith('.ml')]
    subprocess.run(['python3', os.path.join(os.path.dirname(os.path.abspath(__file__)), 'ocaml5_effect.py')] + mls, check=True)
    for m in mls:
        t = open(m).read(); t2 = re.sub(r'= "unix_', '= "caml_unix_', t)
        if t2 != t: open(m, 'w').write(t2)
    return stubs

def sorted_files():
    files = [f for f in os.listdir(WORK) if f.endswith('.ml')]
    r = subprocess.run([OCAMLDEP, '-sort'] + files, cwd=WORK, capture_output=True, text=True, env=ENV)
    if r.returncode != 0:
        print('ocamldep failed:', r.stderr[:2000])
        sys.exit(1)
    return r.stdout.split()

def compile_all():
    stubs = assemble()
    order = sorted_files()
    print(f'{len(order)} files, {len(stubs)} stubs: {sorted(stubs)}')
    for f in order:
        r = subprocess.run([OCAMLC, '-w', '-a'] + LIBDIRS + ['-I', WORK, '-c', f],
                           cwd=WORK, capture_output=True, text=True, env=ENV)
        if r.returncode != 0:
            print(f'=== FAIL {f} ===')
            print((r.stderr or r.stdout)[:3000])
            return False
    # link if oracle driver present
    if os.path.exists(os.path.join(WORK, 'cli_oracle.ml')):
        cmos = [f[:-3] + '.cmo' for f in order]
        r = subprocess.run([OCAMLC] + LIBDIRS + ['-I', WORK, '-o', 'oracle',
                            'unix.cma', 'threads.cma', 'str.cma'] + cmos,
                           cwd=WORK, capture_output=True, text=True, env=ENV)
        if r.returncode != 0:
            print('=== LINK FAIL ===')
            print((r.stderr or r.stdout)[:3000])
            return False
        print('ORACLE BUILD OK')
    else:
        print('COMPILE OK (no oracle driver yet)')
    return True

def genstub(base):
    # compile deps first (assemble + compile everything except base, in order)
    assemble()
    order = sorted_files()
    for f in order:
        if f == base + '.ml':
            break
        r = subprocess.run([OCAMLC, '-thread', '-I', WORK, '-c', f],
                           cwd=WORK, capture_output=True, text=True, env=ENV)
        if r.returncode != 0:
            print(f'dep {f} fails first:')
            print((r.stderr or r.stdout)[:2000])
            return
    # restore real file for -i
    src = open(os.path.join(REPO, 'lib', base + '.ml')).read()
    if base == 'message':
        src = patch_message(src)
    open(os.path.join(WORK, base + '.ml'), 'w').write(src)
    r = subprocess.run([OCAMLC, '-thread', '-I', WORK, '-i', base + '.ml'],
                       cwd=WORK, capture_output=True, text=True, env=ENV)
    if r.returncode != 0:
        print('-i failed:')
        print((r.stderr or r.stdout)[:3000])
        return
    iface = r.stdout
    out = []
    out.append(f'(* AK2 oracle stub for lib/{base}.ml: interface transcribed')
    out.append('   from ocamlc -i; bodies are scripted faces (see CliScript). *)')
    lines = iface.splitlines()
    i = 0
    # split interface into top-level items by leading keyword at col 0
    items = []
    cur = []
    for ln in lines:
        if re.match(r'^(type|val|exception|module|external|class)\b', ln) and cur:
            items.append(cur); cur = [ln]
        else:
            cur.append(ln)
    if cur: items.append(cur)
    for it in items:
        head = it[0]
        text = '\n'.join(it)
        m = re.match(r'^val ([a-z_][A-Za-z0-9_\']*) : (.*)$', head)
        if m:
            name = m.group(1)
            ty = text[len('val ' + name + ' :'):]
            ty = ' '.join(ty.split())
            out.append(f'let {name} : {ty} = failwith "stub:{base}.{name}"')
            continue
        m = re.match(r'^external ([a-z_][A-Za-z0-9_\']*) : (.*)$', head)
        if m:
            name = m.group(1)
            ty = ' '.join(text[len('external ' + name + ' :'):].split())
            ty = ty.split('=')[0].strip()
            out.append(f'let {name} : {ty} = failwith "stub:{base}.{name}"')
            continue
        if head.startswith('module '):
            # module alias or signature block: copy verbatim if alias; else mark TODO
            out.append(text)
            continue
        # type / exception / class: verbatim
        out.append(text)
    dest = os.path.join(ORACLE_SRC, base + '.ml')
    open(dest, 'w').write('\n\n'.join(out) + '\n')
    print(f'stub written: {dest} ({len(out)} items)')

if __name__ == '__main__':
    if len(sys.argv) > 2 and sys.argv[1] == 'genstub':
        genstub(sys.argv[2])
    else:
        compile_all()
