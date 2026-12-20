import sys

def unhex(h):
    if h == '-':
        return ''
    return bytes.fromhex(h).decode('utf-8', 'surrogateescape')

def sla_str(s):
    out = s.replace('\\', '\\\\').replace('"', '\\"')
    return 'bj_lit("' + out + '")'

def opt_str(h):
    if h == '~':
        return 'None'
    return 'Some(' + sla_str(unhex(h)) + ')'

def bool01(v):
    return 'true' if v == '1' else 'false'

def main():
    a_out, canon_a_path, b_template, b_out = sys.argv[1:5]
    lines = open(a_out, encoding='utf-8', newline='').read().split('\n')
    canon = []
    header = None
    traces = {}
    jobs = []
    extras = []
    blocking = []
    for line in lines:
        if line.startswith('ST>'):
            parts = line[3:].split(' ')
            tag = parts[0]
            if tag == 'H':
                header = parts[1:5]
            elif tag in ('TU', 'TN'):
                traces[tag] = [] if parts[1] == '-' else parts[1].split(',')
            elif tag == 'J':
                jobs.append(parts[1:])
            elif tag == 'E':
                extras.append(parts[1:])
            elif tag == 'B':
                blocking.append(parts[1:])
        elif line != '':
            canon.append(line)
    open(canon_a_path, 'w', encoding='utf-8', newline='').write('\n'.join(canon) + '\n')

    # Build chained helper functions, at most 4 pushes each, so no
    # single function's referee expansion grows past the limit.
    steps = []  # list of (name, [body lines])
    trace_pushes = []
    for h in traces.get('TU', []):
        trace_pushes.append(f'    reg.updated_trace.push({sla_str(unhex(h))});')
    for h in traces.get('TN', []):
        trace_pushes.append(f'    reg.notify_trace.push({sla_str(unhex(h))});')
    for i in range(0, max(len(trace_pushes), 1), 4):
        steps.append((f'bj_state_t{len(steps)}', trace_pushes[i:i+4]))
    for idx in range(len(jobs)):
        j = jobs[idx]
        e = extras[idx]
        completed = 'None' if j[8] == '-1' else f'Some({j[8]})'
        body = []
        body.append('    reg.jobs.push(BjJob {')
        body.append(f'        id: {sla_str(unhex(j[0]))},')
        body.append(f'        session_id: {sla_str(unhex(j[1]))},')
        body.append(f'        kind: {j[2]},')
        body.append(f'        status: {j[3]},')
        body.append(f'        body: {sla_str(unhex(j[4]))},')
        body.append(f'        quiet_cancelled: {bool01(j[5])},')
        body.append(f'        claimed: {bool01(j[6])},')
        body.append(f'        started_at_ms: {j[7]},')
        body.append(f'        completed_at_ms: {completed},')
        body.append(f'        cancel_raises: {bool01(j[9])},')
        body.append(f'        cancel_calls: {j[10]},')
        body.append(f'        poll_cursor: {j[11]},')
        body.append(f'        poll_calls: {j[12]},')
        body.append('    });')
        steps.append((f'bj_state_j{idx}', body))
        ebody = []
        ebody.append('    let script: Vec<BjPoll> = Vec::new();')
        if e[3] != '-':
            for item in e[3].split(';'):
                if item == 'N':
                    ebody.append('    script.push(BjPoll::None);')
                elif item == 'R':
                    ebody.append('    script.push(BjPoll::Raise);')
                else:
                    status, bodyhex = item[1:].split(':', 1)
                    ebody.append(f'    script.push(BjPoll::Settle({status}, {sla_str(unhex(bodyhex))}));')
        ebody.append('    let meta: Vec<BjMeta> = Vec::new();')
        if e[4] != '-':
            for item in e[4].split(';'):
                kh, vh = item.split(':', 1)
                ebody.append(f'    meta.push(BjMeta {{ key: {sla_str(unhex(kh))}, value_text: {sla_str(unhex(vh))} }});')
        ebody.append('    reg.extras.push(BjJobExtra {')
        ebody.append(f'        command: {opt_str(e[0])},')
        ebody.append(f'        path: {opt_str(e[1])},')
        ebody.append(f'        model: {opt_str(e[2])},')
        ebody.append('        poll_script: script,')
        ebody.append('        notice_metadata: meta,')
        ebody.append('    });')
        steps.append((f'bj_state_e{idx}', ebody))
    bbody = []
    for b in blocking:
        bbody.append('    reg.blocking.push(BjBlocking {')
        bbody.append(f'        session_id: {sla_str(unhex(b[0]))},')
        bbody.append(f'        id: {sla_str(unhex(b[1]))},')
        bbody.append(f'        type_: {sla_str(unhex(b[2]))},')
        bbody.append(f'        title: {sla_str(unhex(b[3]))},')
        bbody.append(f'        flag: {bool01(b[4])},')
        bbody.append(f'        started_ms: {b[5]},')
        bbody.append('    });')
    steps.append(('bj_state_blocking', bbody))

    code = []
    code.append('fn bj_state_a() -> BjRegistry {')
    code.append('    let reg: BjRegistry = bj_create();')
    code.append(f'    reg.counter = {header[0]};')
    code.append(f'    reg.now_ms = {header[1]};')
    code.append(f'    reg.updated_hook_raises = {bool01(header[2])};')
    code.append(f'    reg.notify_hook_raises = {bool01(header[3])};')
    code.append(f'    return {steps[0][0]}(reg);')
    code.append('}')
    for i, (name, body) in enumerate(steps):
        code.append('')
        code.append(f'fn {name}(reg: BjRegistry) -> BjRegistry {{')
        code.extend(body)
        if i + 1 < len(steps):
            code.append(f'    return {steps[i+1][0]}(reg);')
        else:
            code.append('    return reg;')
        code.append('}')
    template = open(b_template, encoding='utf-8').read()
    out = template.replace('// __STATE_A__', '\n'.join(code))
    open(b_out, 'w', encoding='utf-8').write(out)

main()
