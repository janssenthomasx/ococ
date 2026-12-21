#!/usr/bin/env python3
"""AE11-S1 whole-program link smoke (plan B assembly).

Reads ae11_s1.toml, assembles the listed crates into one .sla
program with assemble.py (symbol isolation, crate sources
unmodified), then dump-sa -> bear build-asm -> as/ld -> native
run on BOTH the whole route and the --object + runtime route.
Stdout of each route must exactly match the manifest's expected
lines. Evidence (logs, assembled source, outputs, verdict) goes
to $EVIDENCE or <repo>/../ae11-evidence-leaf-str-float-01.

Toolchain env overrides: TEST_SLA, SA, SA_STD_PATH, EVIDENCE.
Defaults probe sibling checkouts (sla-frontend, bear-sa, sci-std).
"""
import os, re, subprocess, sys, time, tomllib

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.normpath(os.path.join(HERE, '..', '..'))
SIBLING = os.path.dirname(REPO)

def pick(env, *cands):
    if os.environ.get(env):
        return os.environ[env]
    for c in cands:
        if os.path.exists(c):
            return c
    return cands[-1]

TEST_SLA = pick('TEST_SLA',
                os.path.join(SIBLING, 'sla-frontend/_build/default/test/test_sla.exe'),
                'test_sla')
SA = pick('SA', os.path.join(SIBLING, 'bear-sa/_build/default/bin/main.exe'), 'sa')
EVIDENCE = os.environ.get(
    'EVIDENCE', os.path.join(SIBLING, 'ae11-evidence-leaf-str-float-01'))
WORK = os.path.join(EVIDENCE, 'work')

env = dict(os.environ)
env.setdefault('SA_MAX_SOURCE_BYTES', '268435456')
if not env.get('SA_STD_PATH') and os.path.isdir(os.path.join(SIBLING, 'sci-std')):
    env['SA_STD_PATH'] = os.path.join(SIBLING, 'sci-std')
env['AE11_SMOKE'] = 'ok'
env.pop('AE11_SMOKE_UNSET_XYZ', None)

t0 = time.time()
def step(msg):
    print(f'[{time.strftime("%T")}] {msg} (elapsed {int(time.time()-t0)}s)', flush=True)

def run(cmd, log, timeout=300, stdout=None):
    with open(log, 'wb') as lf:
        p = subprocess.run(cmd, cwd=REPO, env=env, timeout=timeout,
                           stdout=stdout or lf, stderr=lf)
    if p.returncode != 0:
        print(f'FAILED rc={p.returncode}: {" ".join(cmd)}')
        tail = open(log, errors='replace').read().splitlines()[-8:]
        print('\n'.join(tail))
        sys.exit(1)
    return p

def heap_patch(path):
    s = open(path).read()
    s = re.sub(r'SA_HEAP_BYTES,\s*\d+', 'SA_HEAP_BYTES, 2000000000', s)
    open(path, 'w').write(s)

def main():
    manifest = tomllib.load(open(os.path.join(HERE, 'ae11_s1.toml'), 'rb'))
    crates = manifest['crates']
    expected = '\n'.join(manifest['expected']) + '\n'
    os.makedirs(WORK, exist_ok=True)
    step(f"group {manifest['group']} baseline {manifest['baseline'][:8]} "
         f"crates {' '.join(crates)}")

    step('assemble')
    assembled = os.path.join(WORK, 'ae11_s1.sla')
    run([sys.executable, os.path.join(HERE, 'assemble.py'), assembled,
         *crates, '--main', os.path.join(HERE, manifest['main'])],
        os.path.join(EVIDENCE, 'assemble.log'))
    print(open(os.path.join(EVIDENCE, 'assemble.log')).read().strip())

    step('dump-sa')
    unit_sa = os.path.join(WORK, 'unit.sa')
    with open(unit_sa, 'wb') as out:
        run([TEST_SLA, '--dump-sa', assembled],
            os.path.join(EVIDENCE, 'dump.err'), stdout=out)

    # whole route
    step('build-asm whole')
    unit_s = os.path.join(WORK, 'unit.s')
    run([SA, 'build-asm', unit_sa, '-o', unit_s],
        os.path.join(EVIDENCE, 'build.err'))
    heap_patch(unit_s)
    run(['as', '-o', os.path.join(WORK, 'unit.o'), unit_s],
        os.path.join(EVIDENCE, 'as.log'))
    run(['ld', '-o', os.path.join(WORK, 'unit.bin'),
         os.path.join(WORK, 'unit.o')], os.path.join(EVIDENCE, 'ld.log'))
    step('native run whole')
    with open(os.path.join(EVIDENCE, 'sla.txt'), 'wb') as out:
        run([os.path.join(WORK, 'unit.bin')],
            os.path.join(EVIDENCE, 'run.err'), timeout=120, stdout=out)

    # object route: runtime object from @extern lines + --object
    step('build-asm object')
    lines = open(unit_sa).read().splitlines()
    sig = 'i64'
    for line in lines:
        m = re.match(r'@fn main\(\) -> (\S+)', line)
        if m:
            sig = m.group(1)
    externs, seen = [], set()
    for line in lines:
        if line.startswith('@extern '):
            name = line.split('(')[0]
            if name not in seen:
                seen.add(name)
                externs.append(line)
    runtime_sa = os.path.join(WORK, 'runtime.sa')
    open(runtime_sa, 'w').write(
        '// generated: runtime externs + main real signature\n'
        f'@extern main() -> {sig}\n' + '\n'.join(externs) + '\n')
    runtime_s = os.path.join(WORK, 'runtime.s')
    run([SA, 'build-asm', '--fn-size-error', '20000', runtime_sa,
         '--runtime', '-o', runtime_s],
        os.path.join(EVIDENCE, 'runtime.err'), timeout=600)
    heap_patch(runtime_s)
    run(['as', '-o', os.path.join(WORK, 'runtime.o'), runtime_s],
        os.path.join(EVIDENCE, 'as_runtime.log'))
    obj_s = os.path.join(WORK, 'unit_object.s')
    run([SA, 'build-asm', '--fn-size-error', '20000', unit_sa,
         '--object', '-o', obj_s],
        os.path.join(EVIDENCE, 'build_object.err'), timeout=600)
    heap_patch(obj_s)
    run(['as', '-o', os.path.join(WORK, 'unit_object.o'), obj_s],
        os.path.join(EVIDENCE, 'as_object.log'))
    run(['ld', '-o', os.path.join(WORK, 'unit_object.bin'),
         os.path.join(WORK, 'unit_object.o'),
         os.path.join(WORK, 'runtime.o')],
        os.path.join(EVIDENCE, 'ld_object.log'))
    step('native run object')
    with open(os.path.join(EVIDENCE, 'sla_object.txt'), 'wb') as out:
        run([os.path.join(WORK, 'unit_object.bin')],
            os.path.join(EVIDENCE, 'run_object.err'), timeout=120, stdout=out)

    ok = True
    for name in ('sla.txt', 'sla_object.txt'):
        got = open(os.path.join(EVIDENCE, name)).read()
        if got != expected:
            ok = False
            print(f'MISMATCH {name}:\n--- expected ---\n{expected}'
                  f'--- got ---\n{got}')
    verdict = (f"PASS ae11_s1 {manifest['group']} link smoke: "
               f"{len(crates)} crates assembled, whole+object native "
               f"{len(manifest['expected'])} lines, 0 diff"
               if ok else f"FAIL ae11_s1 {manifest['group']} link smoke")
    open(os.path.join(EVIDENCE, 'verdict.txt'), 'w').write(verdict + '\n')
    print(verdict)
    step('done')
    sys.exit(0 if ok else 1)

if __name__ == '__main__':
    main()
