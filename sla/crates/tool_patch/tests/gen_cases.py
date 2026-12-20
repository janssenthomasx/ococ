#!/usr/bin/env python3
# Generates tool_patch_oracle.ml and tool_patch_harness.sla from one
# case spec so both sides run identical cases. Strings travel as
# hex (unhex on both sides) to keep arbitrary bytes exact.
import os, sys

HERE = os.path.dirname(os.path.abspath(__file__))

def B(x):
    if isinstance(x, bytes): return x
    return x.encode("utf-8")

def hx(x):
    return B(x).hex()

ROOT = "/tmp/tp_ab2_root"
HOME = ROOT + "/home"
BOM = b"\xef\xbb\xbf"

# ---------------- pure cases ----------------

PARSE = [
 ("p01", "*** Begin Patch\n*** Add File: a.txt\n+hello\n*** End Patch\n"),
 ("p02", "*** Begin Patch\n*** Add File: a.txt\n+hello\n+world\n*** Update File: b.txt\n@@\n-x\n+y\n*** Delete File: c.txt\n*** End Patch\n"),
 ("p03", "*** Add File: a.txt\n+x\n*** End Patch\n"),
 ("p04", "*** Begin Patch\n*** Add File: a.txt\n+x\n"),
 ("p05", "*** Begin Patch\n"),
 ("p06", "*** Begin Patch\n*** End Patch\n"),
 ("p07", "*** Begin Patch\n*** Environment ID: env-1\n*** Add File: a.txt\n+x\n*** End Patch\n"),
 ("p08", "*** Begin Patch\n*** Environment ID:\n*** Add File: a.txt\n+x\n*** End Patch\n"),
 ("p09", "*** Begin Patch\n*** Add File: a.txt\n+x\n*** Environment ID: env-1\n*** End Patch\n"),
 ("p10", "*** Begin Patch\n*** Add File: a.txt\nhello\n*** End Patch\n"),
 ("p11", "*** Begin Patch\n*** Add File: a.txt\n +x\n*** End Patch\n"),
 ("p12", "*** Begin Patch\n*** Add File: a.txt\n*** Add File: b.txt\n+y\n*** End Patch\n"),
 ("p13", "*** Begin Patch\n*** Delete File: a.txt\nbody\n*** End Patch\n"),
 ("p14", "*** Begin Patch\n*** Delete File: a.txt\n*** Foo: x\n*** End Patch\n"),
 ("p15", "*** Begin Patch\n*** Delete File: a.txt\n*** End Patch\n"),
 ("p16", "*** Begin Patch\n*** Update File: b.txt\n@@ def f():\n-x\n+y\n*** End Patch\n"),
 ("p17", "*** Begin Patch\n*** Update File: b.txt\n-x\n+y\n*** End Patch\n"),
 ("p18", "*** Begin Patch\n*** Update File: b.txt\n@@\n a\n\n-b\n+c\n*** End Patch\n"),
 ("p19", "*** Begin Patch\n*** Update File: b.txt\n@@\n@@\n-x\n*** End Patch\n"),
 ("p20", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\n*** End of File\n*** End Patch\n"),
 ("p21", "*** Begin Patch\n*** Update File: b.txt\n@@\n*** End of File\n*** End Patch\n"),
 ("p22", "*** Begin Patch\n*** Update File: b.txt\n*** End of File\n-x\n+y\n*** End Patch\n"),
 ("p23", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\n*** End of File\n\n@@\n-y\n+z\n*** End Patch\n"),
 ("p24", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\n*** End of File\njunk\n*** End Patch\n"),
 ("p25", "*** Begin Patch\n*** Update File: b.txt\n*** End Patch\n"),
 ("p26", "*** Begin Patch\n*** Update File: b.txt\n@@\n*** End Patch\n"),
 ("p27", "*** Begin Patch\n*** Update File: b.txt\n@@\n*** Add File: a.txt\n+x\n*** End Patch\n"),
 ("p28", "*** Begin Patch\n*** Update File: b.txt\n*** Move to: c.txt\n@@\n-x\n+y\n*** End Patch\n"),
 ("p29", "*** Begin Patch\n*** Update File: b.txt\n*** Move to:\n@@\n-x\n*** End Patch\n"),
 ("p30", "*** Begin Patch\n*** Update File: b.txt\n*** Move to: \n@@\n-x\n*** End Patch\n"),
 ("p31", "*** Begin Patch\n*** Update File: b.txt\n*** Move to:   c.txt  \n@@\n-x\n*** End Patch\n"),
 ("p32", "*** Begin Patch\n*** Update File: b.txt\n*** End of File\n*** Move to: c.txt\n@@\n-x\n+y\n*** End Patch\n"),
 ("p33", "*** Begin Patch\n*** Foo: x\n*** End Patch\n"),
 ("p34", "*** Begin Patch\n*** Add File:a.txt\n+x\n*** End Patch\n"),
 ("p35", "*** Begin Patch\n   *** Add File: a.txt\n+x\n*** End Patch\n"),
 ("p36", "*** Begin Patch\n*** Add File: my file.txt\n+x\n*** End Patch\n"),
 ("p37", "*** Begin Patch\r\n*** Add File: a.txt\r\n+hello\r\n*** End Patch\r\n"),
 ("p38", "\n\n  *** Begin Patch\n*** Add File: a.txt\n+x\n*** End Patch  \n\n"),
 ("p39", "cat <<EOF\n*** Begin Patch\n*** Add File: a.txt\n+x\n*** End Patch\nEOF\n"),
 ("p40", "*** Begin Patch\n*** Update File: b.txt\n@@x\n-x\n*** End Patch\n"),
 ("p41", "*** Begin Patch\n*** Update File: b.txt\n@@\t\n-x\n+y\n*** End Patch\n"),
 ("p42", "*** Begin Patch\n*** Update File: b.txt\n @@ ctx\n-x\n+y\n*** End Patch\n"),
 ("p43", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\njunk\n*** End Patch\n"),
 ("p44", "*** Begin Patch\n*** Update File: b.txt\njunk\n*** End Patch\n"),
 ("p45", "*** Begin Patch\n*** Add File: a.txt\n+\n+x\n*** End Patch\n"),
 ("p46", "*** Begin Patch\n*** Update File: b.txt\n@@\n-\n+\n*** End Patch\n"),
 ("p47", "*** Begin Patch\n*** Update File: b.txt\n@@ ctx  \n-x\n*** End Patch\n"),
 ("p48", "*** Begin Patch\n*** Update File: b.txt\n@@  ctx\n-x\n*** End Patch\n"),
 ("p49", "*** Begin Patch\n*** Delete File: a.txt\n*** Delete File: b.txt\n*** End Patch\n"),
 ("p50", "*** Begin Patch\n*** Add File: a.txt\n+x\n*** Delete File: b.txt\n*** End Patch\n"),
 ("p51", "*** Begin Patch\r\n*** Update File: b.txt\r\n@@\r\n-x\r\n+y\r\n*** End Patch\r\n"),
 ("p52", "*** Begin Patch\n*** Environment ID:  spaced id \n*** Delete File: a.txt\n*** End Patch\n"),
 ("p53", "*** Begin Patch\n*** Delete File: a.txt\n*** Environment ID: env-1\n*** End Patch\n"),
 ("p54", "*** Begin Patch\n*** Environment ID: env-1\n*** End Patch\n"),
 ("p55", "*** Begin Patch *** End Patch\n"),
 ("p56", "*** Begin Patch\n*** Add File: \n+x\n*** End Patch\n"),
 ("p57", "*** Begin Patch\n*** Update File: b.txt\n@@\n+only\n*** End Patch\n"),
 ("p58", "*** Begin Patch\n*** Update File: b.txt\n@@ one\n-a\n@@ two\n-b\n+c\n*** End Patch\n"),
 ("p59", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\n*** End of File  \n*** End Patch\n"),
 ("p60", "*** Begin Patch\n*** Update File: b.txt\n@@\n *** End of File\n-x\n*** End Patch\n"),
 ("p61", "*** Begin Patch\n*** Update File: b.txt\n@@\n *** Add File: a.txt\n-x\n*** End Patch\n"),
 ("p62", "*** Begin Patch\n*** Add File: a.txt\n++x\n*** End Patch\n"),
 ("p63", "*** Begin Patch\n*** Delete File:  a.txt \n*** End Patch\n"),
 ("p64", "*** Begin Patch\n*** Update File: b.txt\n*** Move to: b.txt\n@@\n-x\n*** End Patch\n"),
 ("p65", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\n*** End of File\n*** End of File\n*** End Patch\n"),
 ("p66", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\n*** End of File\n*** Add File: a.txt\n+y\n*** End Patch\n"),
 ("p67", "*** Begin Patch\n*** Add File: a.txt\n+x\n*** Update File: b.txt\n*** End Patch\n"),
 ("p68", "  \n\t\n"),
 ("p69", "*** Begin Patch\n*** Update File: b.txt\n@@ \n-x\n*** End Patch\n"),
 ("p70", "*** Begin Patch\n*** Update File: b.txt\n-x\n*** End of File\n*** End Patch\n"),
 ("p71", "*** Begin Patch\n*** Update File: b.txt\n*** End of File\n*** End Patch\n"),
 ("p72", "*** Begin Patch\n*** Add File: a.txt\n+x\n*** End Patch\n*** End Patch\n"),
 ("p73", "*** Begin Patch\n*** Add File: a.txt\n+x\n *** Add File: b.txt\n+y\n*** End Patch\n"),
 ("p74", "*** Begin Patch\n*** Update File: b.txt\n@@\n-x\n*** End of File\n   \n@@\n-y\n+z\n*** End Patch\n"),
]

HEREDOC = [
 ("h01", "cat <<EOF\nbody\nEOF\n"),
 ("h02", "<<'EOF'\nbody\nEOF\n"),
 ("h03", '<<"EOF"\nbody\nEOF\n'),
 ("h04", "<<EOF\nbody\nEOF\n"),
 ("h05", "cat<<EOF\nbody\nEOF\n"),
 ("h06", "cat   <<EOF\nbody\nEOF\n"),
 ("h07", "<<EOF1\nbody\nEOF1\n"),
 ("h08", "<<'EOF\"\nbody\nEOF\n"),
 ("h09", "<<EOF\nbody\n"),
 ("h10", "<<EOF\nbody\nEOF junk\n"),
 ("h11", "<<EOF\nbody\nEOF  \n\n"),
 ("h12", "<<EOF\none\nEOF\ntwo\nEOF\n"),
 ("h13", "<<EOF\nbody\r\nEOF\r\n"),
 ("h14", "<<\nbody\nEOF\n"),
 ("h15", "<<EOFx\nbody\nEOF\n"),
 ("h16", "cat\t<<EOF\nbody\nEOF\n"),
 ("h17", " <<EOF\nbody\nEOF\n"),
 ("h18", "<<EOF\nbody\nEOF"),
 ("h19", "<<_E\nbody\n_E\n"),
 ("h20", "<<EOF junk\nbody\nEOF\n"),
 ("h21", "<<EOF \t \nbody\nEOF\n"),
 ("h22", "cat <<EOF\n*** Begin Patch\n*** End Patch\nEOF\n"),
 ("h23", "<<EOF\n\nEOF\n"),
 ("h24", "catalog <<EOF\nbody\nEOF\n"),
]

TRIM = [
 ("t01", "  hello \t "),
 ("t02", " hello "),
 ("t03", "　hello　"),
 ("t04", "﻿hello﻿"),
 ("t05", " hello "),
 ("t06", b"\xff hello \xff"),
 ("t07", "   \t\n "),
 ("t08", ""),
 ("t09", "​hello​"),
 ("t10", "\v\fhello\r\n"),
 ("t11", " hello "),
 ("t12", "x"),
]

CP = [
 ("c01", "abc"),
 ("c02", "café"),
 ("c03", b"\xc3\x28"),
 ("c04", b"\xe2\x82"),
 ("c05", "a😀b"),
 ("c06", b"\xf5\x80"),
 ("c07", b"\xc0\x80"),
 ("c08", b"\xe2\x82\xac"),
 ("c09", b"\xf0\x9f\x98"),
]

BOMC = [
 ("b01", "hello"),
 ("b02", BOM + b"hello"),
 ("b03", BOM + BOM + b"hello"),
 ("b04", BOM),
 ("b05", b"he" + BOM + b"llo"),
 ("b06", BOM + BOM),
]

UTF8C = [
 ("u01", b"ascii"),
 ("u02", "café € 😀".encode()),
 ("u03", b"\xc0\x80"),
 ("u04", b"\xe0\x80\x80"),
 ("u05", b"\xed\xa0\x80"),
 ("u06", b"\xf4\x90\x80\x80"),
 ("u07", b"\xf0\x9f\x98"),
 ("u08", b"\x80\x80"),
 ("u09", b"a\xc2"),
 ("u10", b"ok\xffbad\xc3\xa9"),
 ("u11", b"\xf5\x80\x80\x80"),
 ("u12", b"\xe1\x80\x62"),
 ("u13", b"\xe0\xa0\x80"),
 ("u14", b"\xed\x9f\xbf"),
 ("u15", b"\xf0\x90\x80\x80"),
 ("u16", b"\xf4\x8f\xbf\xbf"),
 ("u17", b""),
 ("u18", b"\xc2\x80"),
]

NORM = [
 ("n01", "café"),
 ("n02", "café"),
 ("n03", "“x” ‘y’"),
 ("n04", "a b"),
 ("n05", "a—b–c−d"),
 ("n06", "à̕"),
 ("n07", b"a\xffb"),
 ("n08", "  café  "),
 ("n09", "Å"),
 ("n10", "Å"),
 ("n11", "ﬀ"),
 ("n12", "Ω"),
]

SEEK = [
 ("s01", ["a","b","c"], ["b"], 0, False),
 ("s02", ["a ","b"], ["a"], 0, False),
 ("s03", ["  a","b"], ["a"], 0, False),
 ("s04", ["say “hi”"], ['say "hi"'], 0, False),
 ("s05", ["café"], ["café"], 0, False),
 ("s06", ["x ", "x"], ["x"], 0, False),
 ("s07", ["a","b","c"], ["b","c"], 0, True),
 ("s08", ["a","b","c"], ["b","c"], 2, True),
 ("s09", ["a"], [], 0, False),
 ("s10", ["a"], ["a","b"], 0, False),
 ("s11", ["a","b","a"], ["a"], 1, False),
 ("s12", ["a","b"], ["c"], 0, False),
 ("s13", ["a"," b "], ["b"], 0, True),
 ("s14", ["a b"], ["a b"], 0, False),
 ("s15", ["a","b"], ["b",""], 0, False),
 ("s16", ["", "x"], [""], 0, False),
 ("s17", ["x"], ["x"], 5, False),
 ("s18", ["a—b"], ["a-b"], 0, False),
 ("s19", ["a","b","c","b"], ["b"], 2, False),
 ("s20", ["a","b"], ["a","b"], 0, True),
 ("s21", ["a", "“x”"], ['"x"'], 1, True),
 ("s22", ["a","b","a","b"], ["a","b"], 1, False),
]

def CH(ctx, eof, olds, news):
    return (ctx, eof, olds, news)

DERIVE = [
 ("d01", "f.txt", [CH(None, False, ["b"], ["B"])], "a\nb\nc\n"),
 ("d02", "f.txt", [CH("sec", False, ["b"], ["B"])], "sec\na\nb\n"),
 ("d03", "f.txt", [CH("nope", False, ["b"], ["B"])], "a\nb\n"),
 ("d04", "f.txt", [CH(None, False, [], ["z"])], "a\nb\n"),
 ("d05", "f.txt", [CH(None, False, [], ["z"]), CH(None, False, ["a"], ["A"])], "a\nb\n"),
 ("d06", "f.txt", [CH(None, False, ["b",""], ["c",""])], "a\nb"),
 ("d07", "f.txt", [CH(None, False, [""], ["x"])], "a\nb\n"),
 ("d08", "f.txt", [CH(None, False, ["","",""], ["x"])], "a\n\nb\n"),
 ("d09", "f.txt", [CH(None, False, ["x","y"], ["z"])], "a\nb\n"),
 ("d10", "f.txt", [CH(None, True, ["b"], ["B"])], "a\nb\n"),
 ("d11", "f.txt", [CH(None, True, ["a"], ["A"])], "a\nb\n"),
 ("d12", "f.txt", [CH(None, False, ["b"], ["B"])], "a\nb"),
 ("d13", "f.txt", [CH(None, False, ["a"], ["A"])], "a\n\n\n"),
 ("d14", "f.txt", [CH(None, False, ["a"], ["A"])], BOM + b"a\n"),
 ("d15", "f.txt", [CH(None, False, ["x"], [BOM + b"y", "x"])], "x\n"),
 ("d16", "f.txt", [CH(None, False, [], ["x"])], ""),
 ("d17", "f.txt", [CH(None, False, ["a"], ["A"]), CH(None, False, ["c"], ["C"])], "a\nb\nc\n"),
 ("d18", "f.txt", [CH(None, False, ["b"], ["B"]), CH("a", False, ["c"], ["C"])], "a\nb\nc\n"),
 ("d19", "f.txt", [CH(None, False, [""], ["x"])], "a\n\nb\n"),
 ("d20", "f.txt", [CH(None, False, ["b"], ["B"])], "a\r\nb\r\n"),
 ("d21", "f.txt", [CH(None, False, ["a","b"], [])], "a\nb\nc\n"),
 ("d22", "f.txt", [CH("b", False, ["c"], ["C"]), CH(None, False, ["a"], ["A"])], "a\nb\nc\n"),
 ("d23", "f.txt", [CH(None, False, ["b",""], ["", "c"])], "a\nb"),
 ("d24", "f.txt", [CH(None, False, ["b"], ["B"])], BOM + BOM + b"a\nb\n"),
 ("d25", "f.txt", [CH(None, False, ["b",""], ["B",""])], "a\nb\n\n"),
 ("d26", "f.txt", [CH(None, False, [], ["x"]), CH(None, False, [], ["y"])], "a\n"),
]

DIFF = [
 ("f01", 2, "f.txt", "a\nb\nc\n", "a\nB\nc\n"),
 ("f02", 0, "f.txt", "", "x\ny\n"),
 ("f03", 1, "f.txt", "x\ny\n", ""),
 ("f04", 2, "f.txt", "", ""),
 ("f05", 2, "f.txt", "a\nb\n", "a\nb\n"),
 ("f06", 2, "f.txt", "a\nb", "a\nB"),
 ("f07", 2, "f.txt", "a\nb", "a\nb\n"),
 ("f08", 2, "f.txt", "a\nb\n", "a\nb"),
 ("f09", 2, "f.txt", "x\nx\nx\n", "x\ny\nx\n"),
 ("f10", 2, "f.txt", "a\n\nb\n", "a\n\n\nb\n"),
 ("f11", 0, "f.txt", "", "single"),
 ("f12", 1, "f.txt", "single", ""),
 ("f13", 2, "f.txt", "1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n", "1\n2\nX\n4\n5\n6\n7\n8\n9\nY\n"),
 ("f14", 2, "f.txt", "café\n", "café\n"),
 ("f15", 2, "dir/f.txt", "a\n", "b\n"),
]
# grouping boundary cases
_lines = [f"L{i}" for i in range(1, 31)]
DIFF.append(("f16", 2, "f.txt", "\n".join(_lines) + "\n",
             "\n".join(_lines[:4] + ["X5"] + _lines[5:13] + ["X14"] + _lines[14:]) + "\n"))
DIFF.append(("f17", 2, "f.txt", "\n".join(_lines) + "\n",
             "\n".join(_lines[:4] + ["X5"] + _lines[5:14] + ["X15"] + _lines[15:]) + "\n"))
# threshold fallback
_big_a = "\n".join(f"a{i}" for i in range(4100)) + "\n"
_big_b = "\n".join(f"b{i}" for i in range(4100)) + "\n"
DIFF.append(("f18", 2, "f.txt", _big_a, _big_b))
DIFF.append(("f19", 2, "f.txt", "a\nb\nc\nd\ne\nf\ng\nh\ni\nj\nk\nl\n", "X\nb\nc\nd\ne\nf\ng\nh\ni\nj\nk\nY\n"))
DIFF.append(("f20", 2, "f.txt", "a\nb", "a\nB\n"))
DIFF.append(("f21", 2, "f.txt", "a\nb\n", "a\nB"))

TRIMDIFF = [
 ("td01", "Index: f\n===================================================================\n--- f\n+++ f\n"),
 ("td02", "Index: f\n--- f\n+++ f\n@@ -1 +1 @@\n-  x\n+  y\n"),
 ("td03", "Index: f\n--- f\n+++ f\n@@ -1 +1 @@\n-x\n+y\n"),
 ("td04", "Index: f\n--- f\n+++ f\n@@ -1 +1 @@\n-\tx\n+\ty\n"),
 ("td05", "Index: f\n--- f\n+++ f\n@@ -1,2 +1,2 @@\n+ \n+  x\n"),
 ("td06", "Index: f\n--- f\n+++ f\n@@ -1 +1 @@\n- x\n+ y\n"),
 ("td07", "Index: f\n--- f\n+++ f\n@@ -1 +1 @@\n+ \n+  \n"),
 ("td08", "Index: f\n--- f\n+++ f\n@@ -1,2 +1,2 @@\n   ctx\n-  x\n+  y\n"),
 ("td09", "Index: f\n--- f\n+++ f\n@@ -1 +1 @@\n+\n+  x\n"),
 ("td10", "Index: f\n--- f\n+++ f\n@@ -1 +1 @@\n-    deep\n+  shallow\n"),
]

CAUSE = [
 (4, "EACCES"), (5, "EPERM"), (2, "ENOTDIR"), (3, "EISDIR"), (1, "ENOENT"),
 (6, "EEXIST"), (7, "ENOSPC"), (8, "EROFS"), (9, "ELOOP"), (10, "ENAMETOOLONG"),
 (11, "EIO"), (13, "EINVAL"), (12, "ENOTEMPTY"), (14, "EXDEV"),
]

# ---------------- resolve cases ----------------
RESOLVE_SEEDS = [
 ("proj/.git", 2, "", 0o755),
 ("proj/src/f.txt", 1, "hi\n", 0o644),
 ("outside/.git", 2, "", 0o755),
 ("outside/o.txt", 1, "out\n", 0o644),
 ("proj/linkdir", 3, "../outside", 0o777),
 ("home/h.txt", 1, "home\n", 0o644),
 ("plain/p.txt", 1, "p\n", 0o644),
]
RESOLVE = [
 ("r01", "proj", "src/f.txt"),
 ("r02", "proj", "src/../src/f.txt"),
 ("r03", "proj", "../outside/o.txt"),
 ("r04", "proj", ROOT + "/resolve/outside/o.txt"),
 ("r05", "proj", "~/h.txt"),
 ("r06", "proj", "linkdir/o.txt"),
 ("r07", "proj", "new/deep.txt"),
 ("r08", "proj", "."),
 ("r09", "proj", ""),
 ("r10", "proj/src", "../src/f.txt"),
 ("r11", "proj", ROOT + "/resolve/proj/src/f.txt"),
 ("r12", "proj", "src"),
 ("r13", "proj", ROOT + "/resolve/proj"),
 ("r14", "proj", "~"),
 ("r15", "proj", "~/../outside/o.txt"),
 ("r16", "proj", "linkdir"),
 ("r17", "plain", "p.txt"),
 ("r18", "plain", "../proj/src/f.txt"),
 ("r19", "proj", "linkdir/new.txt"),
 ("r20", "proj", "/etc/hosts"),
]

# ---------------- exec cases ----------------
# seeds: (rel, kind, data, mode) kind 1 file 2 dir 3 link 4 fifo
# auth: (action, resource, decision, msg) decision 0 allow 1 deny 2 raise
# fmt: (rel, kind, arg, code)
def F(rel, content, mode=0o644): return (rel, 1, content, mode)
def D(rel, mode=0o755): return (rel, 2, "", mode)
def L(rel, target): return (rel, 3, target, 0o777)
def FIFO(rel): return (rel, 4, "", 0o644)

def P(*lines):
    return "\n".join(lines) + "\n"

EXEC = [
 dict(tag="e01", seeds=[], patch=P("*** Begin Patch","*** Add File: a.txt","+hello","*** End Patch")),
 dict(tag="e02", seeds=[], patch=P("*** Begin Patch","*** Add File: deep/nested/dir/a.txt","+x","*** End Patch")),
 dict(tag="e03", seeds=[F("proj/a.txt","old\n")], patch=P("*** Begin Patch","*** Add File: a.txt","+new","*** End Patch")),
 dict(tag="e04", seeds=[], patch=P("*** Begin Patch","*** Add File: a.txt","*** End Patch")),
 dict(tag="e05", seeds=[], patch="*** Begin Patch\n*** Add File: a.txt\n+" + (BOM + b"hi").decode("utf-8", "surrogateescape") + "\n*** End Patch\n"),
 dict(tag="e06", seeds=[F("proj/a.txt","bye\n")], patch=P("*** Begin Patch","*** Delete File: a.txt","*** End Patch")),
 dict(tag="e07", seeds=[], patch=P("*** Begin Patch","*** Delete File: a.txt","*** End Patch")),
 dict(tag="e08", seeds=[D("proj/adir")], patch=P("*** Begin Patch","*** Delete File: adir","*** End Patch")),
 dict(tag="e09", seeds=[FIFO("proj/fifo")], patch=P("*** Begin Patch","*** Delete File: fifo","*** End Patch")),
 dict(tag="e10", seeds=[F("proj/real.txt","data\n"), L("proj/link.txt","real.txt")], patch=P("*** Begin Patch","*** Delete File: link.txt","*** End Patch")),
 dict(tag="e11", seeds=[L("proj/dangle.txt","nowhere")], patch=P("*** Begin Patch","*** Delete File: dangle.txt","*** End Patch")),
 dict(tag="e12", seeds=[F("proj/a.txt","one\ntwo\nthree\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@"," two","-three","+THREE","*** End Patch")),
 dict(tag="e13", seeds=[F("proj/a.txt","    x = 1\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@"," x = 1","-    x = 1","+    x = 2","*** End Patch")),
 dict(tag="e14", seeds=[F("proj/a.txt","say “hi”\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@",'-say "hi"','+say "bye"',"*** End Patch")),
 dict(tag="e15", seeds=[F("proj/a.txt","café\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-café","+thé","*** End Patch")),
 dict(tag="e16", seeds=[F("proj/a.txt","a\nb\nc\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-c","+C","*** End of File","*** End Patch")),
 dict(tag="e17", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","+z","*** End Patch")),
 dict(tag="e18", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-nope","+x","*** End Patch")),
 dict(tag="e19", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@ missing","-a","+x","*** End Patch")),
 dict(tag="e20", seeds=[], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+x","*** End Patch")),
 dict(tag="e21", seeds=[D("proj/adir")], patch=P("*** Begin Patch","*** Update File: adir","@@","-a","+x","*** End Patch")),
 dict(tag="e22", seeds=[F("proj/a.txt", b"bad\xff\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-bad","+x","*** End Patch")),
 dict(tag="e23", seeds=[F("proj/a.txt", BOM + b"a\nb\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-b","+B","*** End Patch")),
 dict(tag="e24", seeds=[F("proj/a.txt","a\nb")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-b","+B","*** End Patch")),
 dict(tag="e25", seeds=[F("proj/a.txt","a\r\nb\r\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-b","+B","*** End Patch")),
 dict(tag="e26", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: b.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e27", seeds=[F("proj/a.txt","a\n"), F("proj/b.txt","old b\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: b.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e28", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e29", seeds=[F("proj/Foo.txt","upper\n"), F("proj/foo.txt","lower\n")], patch=P("*** Begin Patch","*** Update File: Foo.txt","*** Move to: foo.txt","@@","-upper","+UPPER","*** End Patch")),
 dict(tag="e30", seeds=[F("proj/Foo.txt","upper\n")], patch=P("*** Begin Patch","*** Update File: Foo.txt","*** Move to: foo.txt","@@","-upper","+UPPER","*** End Patch")),
 dict(tag="e31", seeds=[F("proj/a.txt","a\n"), D("proj/bdir")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: bdir","@@","-a","+A","*** End Patch")),
 dict(tag="e32", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: new/deep/b.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e33", seeds=[], patch=P("*** Begin Patch","*** Add File: a.txt","+one","*** Update File: a.txt","@@","-one","+two","*** End Patch")),
 dict(tag="e34", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** Delete File: a.txt","*** End Patch")),
 dict(tag="e35", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Delete File: a.txt","*** Add File: a.txt","+fresh","*** End Patch")),
 dict(tag="e36", seeds=[], patch=P("*** Begin Patch","*** Add File: a.txt","+one","*** Delete File: a.txt","*** End Patch")),
 dict(tag="e37", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Delete File: a.txt","*** Delete File: a.txt","*** End Patch")),
 dict(tag="e38", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Delete File: a.txt","*** Update File: a.txt","@@","-a","+x","*** End Patch")),
 dict(tag="e39", seeds=[F("proj/a.txt","a\nb\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** Update File: a.txt","@@","-b","+B","*** End Patch")),
 dict(tag="e40", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: b.txt","@@","-a","+A","*** Update File: b.txt","@@","-A","+AA","*** End Patch")),
 dict(tag="e41", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: b.txt","@@","-a","+A","*** Update File: a.txt","@@","-A","+x","*** End Patch")),
 dict(tag="e42", seeds=[], auth=[("external_directory","",1,"")], patch=P("*** Begin Patch","*** Add File: ../outside.txt","+x","*** End Patch")),
 dict(tag="e43", seeds=[], auth=[("edit","",1,"")], patch=P("*** Begin Patch","*** Add File: ../outside.txt","+x","*** End Patch")),
 dict(tag="e44", seeds=[F("proj/a.txt","a\n")], auth=[("external_directory","",1,"")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: ../moved.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e45", seeds=[F("proj/a.txt","a\n")], auth=[("edit","",1,"")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e46", seeds=[F("proj/a.txt","a\n")], auth=[("edit","",2,"user said no")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e47", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",1,"formatted\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e48", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",1,BOM + b"formatted\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e49", seeds=[F("proj/a.txt",BOM + b"a\n")], fmt=[("proj/a.txt",1,"formatted\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e50", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",3,"",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e51", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",2,"sneaky\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e52", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",6,"formatter exploded",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e53", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",1,b"bad\xff\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e54", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",7,"",4)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e55", seeds=[D("proj/bdir")], patch=P("*** Begin Patch","*** Add File: ok.txt","+x","*** Add File: bdir","+y","*** End Patch")),
 dict(tag="e56", seeds=[F("proj/f.txt","x\n")], patch=P("*** Begin Patch","*** Add File: f.txt/g.txt","+y","*** End Patch")),
 dict(tag="e57", seeds=[F("proj/f.txt","x\n")], patch=P("*** Begin Patch","*** Update File: f.txt/g.txt","@@","-a","+x","*** End Patch")),
 dict(tag="e58", seeds=[F("proj/real.txt","a\n"), L("proj/link.txt","real.txt")], patch=P("*** Begin Patch","*** Update File: link.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e59", seeds=[L("proj/dangle.txt","nowhere")], patch=P("*** Begin Patch","*** Update File: dangle.txt","@@","-a","+x","*** End Patch")),
 dict(tag="e60", seeds=[F("proj/a.txt","old\n",0o444)], patch=P("*** Begin Patch","*** Add File: a.txt","+new","*** End Patch")),
 dict(tag="e61", seeds=[F("proj/a.txt","a\n",0o444)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e62", seeds=[F("proj/ro/a.txt","a\n"), D("proj/ro",0o555)], patch=P("*** Begin Patch","*** Delete File: ro/a.txt","*** End Patch")),
 dict(tag="e63", seeds=[D("proj/ro",0o555)], patch=P("*** Begin Patch","*** Add File: ro/a.txt","+x","*** End Patch")),
 dict(tag="e64", seeds=[D("proj/ro",0o555)], patch=P("*** Begin Patch","*** Add File: ro/sub/a.txt","+x","*** End Patch")),
 dict(tag="e65", seeds=[F("proj/a.txt","a\n",0o000)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e66", seeds=[F("proj/nox/a.txt","a\n"), D("proj/nox",0o444)], patch=P("*** Begin Patch","*** Update File: nox/a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e67", seeds=[F("proj/a.txt"," \n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","  ","+  x","*** End Patch")),
 dict(tag="e68", seeds=[], patch=""),
 dict(tag="e69", seeds=[], patch="not a patch\n"),
 dict(tag="e70", seeds=[], patch=P("*** Begin Patch","*** End Patch")),
 dict(tag="e71", seeds=[], patch=P("*** Begin Patch","*** Environment ID: e1","*** End Patch")),
 dict(tag="e72", seeds=[], patch="cat <<EOF\n*** Begin Patch\n*** Add File: a.txt\n+x\n*** End Patch\nEOF\n"),
 dict(tag="e73", seeds=[F("proj/a.txt","a\n\nb\n")], patch="*** Begin Patch\n*** Update File: a.txt\n@@\n a\n\n-b\n+c\n*** End Patch\n"),
 dict(tag="e74", seeds=[F("proj/a.txt","a\nb")], patch="*** Begin Patch\n*** Update File: a.txt\n@@\n-b\n\n+c\n*** End Patch\n"),
 dict(tag="e75", seeds=[], patch=P("*** Begin Patch","*** Add File: a.txt","+one","*** Update File: a.txt","*** Move to: b.txt","@@","-one","+two","*** End Patch")),
 dict(tag="e76", seeds=[L("proj/loop.txt","loop.txt")], patch=P("*** Begin Patch","*** Delete File: loop.txt","*** End Patch")),
 dict(tag="e77", seeds=[], patch=P("*** Begin Patch","*** Update File: " + "x"*300 + ".txt","@@","-a","+x","*** End Patch")),
 dict(tag="e78", seeds=[], patch=P("*** Begin Patch","*** Add File: " + "y"*300 + ".txt","+x","*** End Patch")),
 dict(tag="e79", seeds=[F("proj/a.txt","a\n"), F("proj/bdir/keep.txt","k\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: bdir","@@","-a","+A","*** End Patch")),
 dict(tag="e80", seeds=[F("proj/case/Foo.txt","upper\n"), F("proj/case/foo.txt","lower\n"), D("proj/case",0o555)], patch=P("*** Begin Patch","*** Update File: case/Foo.txt","*** Move to: case/foo.txt","@@","-upper","+UPPER","*** End Patch")),
 dict(tag="e81", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/b.txt",1,"moved+formatted\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: b.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e82", seeds=[F("proj/a.txt","a\nb\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** Update File: a.txt","@@","-b","+B","*** Add File: c.txt","+c","*** End Patch")),
 dict(tag="e83", seeds=[F("proj/a.txt","a\nb\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","-b","*** End Patch")),
 dict(tag="e84", seeds=[], patch=P("*** Begin Patch","*** Add File: a.txt","+","+","*** End Patch")),
 dict(tag="e85", seeds=[F("proj/a.txt","x\n")], patch="*** Begin Patch\n*** Update File: a.txt\n@@\n+" + (BOM + b"y").decode("utf-8","surrogateescape") + "\n x\n*** End Patch\n"),
 dict(tag="e86", seeds=[D("outside/.git"), F("outside/o.txt","out\n")], patch=P("*** Begin Patch","*** Update File: ../outside/o.txt","@@","-out","+OUT","*** End Patch")),
 dict(tag="e87", seeds=[], patch=P("*** Begin Patch","*** Add File: a.txt","+one","*** Add File: a.txt","+two","*** End Patch")),
 dict(tag="e88", seeds=[F("proj/a.txt","a\n"), F("proj/b.txt","b\n")], patch=P("*** Begin Patch","*** Delete File: b.txt","*** Update File: a.txt","*** Move to: b.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e89", seeds=[F("proj/a.txt","ctx   \na\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@ ctx","-a","+A","*** End Patch")),
 dict(tag="e90", seeds=[F("outside/o.txt","out\n"), L("proj/linkdir","../outside")], patch=P("*** Begin Patch","*** Add File: linkdir/new.txt","+x","*** End Patch")),
 dict(tag="e91", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",4,"",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e92", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",5,"",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e93", seeds=[F("proj/a.txt","a\n"), F("proj/b.txt","b\n")], fmt=[("proj/a.txt",1,"fa\n",0),("proj/b.txt",1,"fb\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** Update File: b.txt","@@","-b","+B","*** End Patch")),
 dict(tag="e94", seeds=[F("proj/a.txt","a\n")], auth=[("external_directory","",2,"ext boom")], patch=P("*** Begin Patch","*** Add File: ../x.txt","+x","*** End Patch")),
 dict(tag="e95", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** Delete File: missing.txt","*** End Patch")),
 dict(tag="e96", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: ./a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e97", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: sub/../a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e98", seeds=[], patch=P("*** Begin Patch","*** Add File: ~/h.txt","+home","*** End Patch")),
 dict(tag="e99", seeds=[F("proj/a.txt","a\nb\nc\nd\ne\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","@@","-e","+E","*** End Patch")),
 dict(tag="e100", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: sub/../b.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e101", seeds=[F("proj/Foo.txt","upper\n"), F("proj/foo.txt/keep.txt","k\n")], patch=P("*** Begin Patch","*** Update File: Foo.txt","*** Move to: foo.txt","@@","-upper","+UPPER","*** End Patch")),
 dict(tag="e102", seeds=[F("proj/Foo.txt","upper\n"), D("proj/foo.txt")], patch=P("*** Begin Patch","*** Update File: Foo.txt","*** Move to: foo.txt","@@","-upper","+UPPER","*** End Patch")),
 dict(tag="e103", seeds=[D("proj/realdir"), L("proj/linkdir","realdir")], patch=P("*** Begin Patch","*** Add File: linkdir","+x","*** End Patch")),
 dict(tag="e104", seeds=[L("proj/link.txt","sub/real.txt")], patch=P("*** Begin Patch","*** Add File: link.txt","+x","*** End Patch")),
 dict(tag="e105", seeds=[L("proj/link.txt","real.txt")], patch=P("*** Begin Patch","*** Add File: link.txt","+x","*** End Patch")),
 dict(tag="e106", seeds=[F("proj/ro/a.txt","a\n"), D("proj/ro",0o555)], patch=P("*** Begin Patch","*** Update File: ro/a.txt","*** Move to: b.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e107", seeds=[F("outside/o.txt","out\n")], auth=[("external_directory", ROOT + "/e107/outside2/*", 1, "")], patch=P("*** Begin Patch","*** Update File: ../outside/o.txt","*** Move to: ../outside2/x.txt","@@","-out","+OUT","*** End Patch")),
 dict(tag="e108", seeds=[F("proj/a.txt",'say "hi"\nbody\n')], patch=P("*** Begin Patch","*** Update File: a.txt","@@ say “hi”","-body","+BODY","*** End Patch")),
 dict(tag="e109", seeds=[], patch="   \n\t\n"),
 dict(tag="e110", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: ./a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e111", seeds=[], patch=P("*** Begin Patch","*** Add File: " + ROOT + "/e111/proj/abs.txt","+x","*** End Patch")),
 dict(tag="e112", seeds=[F("proj/a.txt", BOM + b"bye\n")], patch=P("*** Begin Patch","*** Delete File: a.txt","*** End Patch")),
 dict(tag="e113", seeds=[F("proj/a.txt", BOM + BOM + b"a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e114", seeds=[F("proj/a.txt", BOM + b"a\n")], fmt=[("proj/a.txt",1,BOM + b"formatted\n",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
 dict(tag="e115", seeds=[F("proj/a.txt","a\n")], patch=P("*** Begin Patch","*** Update File: a.txt","*** Move to: b.txt","@@","-a","+A","*** Delete File: b.txt","*** End Patch")),
 dict(tag="e116", seeds=[F("proj/a.txt","a\n")], fmt=[("proj/a.txt",1,"",0)], patch=P("*** Begin Patch","*** Update File: a.txt","@@","-a","+A","*** End Patch")),
]

def expand_seeds(seeds):
    out = {}
    for rel, kind, data, mode in seeds:
        parts = rel.split("/")
        for i in range(1, len(parts)):
            p = "/".join(parts[:i])
            if p not in out:
                out[p] = (p, 2, "", 0o755)
        out[rel] = (rel, kind, data, mode)
    return [out[k] for k in sorted(out.keys(), key=lambda s: (s.count("/"), s))]

# ---------------- OCaml oracle emitter ----------------

OCAML_HEAD = r'''
let unhex s =
  let n = String.length s / 2 in
  let b = Bytes.create n in
  for i = 0 to n - 1 do
    Bytes.set b i (Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))
  done;
  Bytes.to_string b

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c >= 32 && Char.code c < 127 -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents b

let ps tag s = Printf.printf "%s|%s\n" tag (esc s)
let pi tag i = Printf.printf "%s|%d\n" tag i
let pb tag b = Printf.printf "%s|%s\n" tag (if b then "true" else "false")
let pf tag b = Printf.printf "%s|%d\n" tag (if b then 1 else 0)

let show_chunk tag (c : Tool_patch.chunk) =
  Printf.printf "%s|%d|%s|%d|%d|%d\n" tag
    (match c.change_context with Some _ -> 1 | None -> 0)
    (esc (Option.value c.change_context ~default:""))
    (if c.end_of_file then 1 else 0)
    (List.length c.old_lines) (List.length c.new_lines);
  List.iteri (fun i l -> Printf.printf "%s.o%d|%d|%s\n" tag i (String.length l) (esc l)) c.old_lines;
  List.iteri (fun i l -> Printf.printf "%s.n%d|%d|%s\n" tag i (String.length l) (esc l)) c.new_lines

let show_parse tag patch =
  match Tool_patch.parse patch with
  | Error e -> Printf.printf "%s|ERROR|%s\n" tag (esc e)
  | Ok hunks ->
      Printf.printf "%s|OK|%d\n" tag (List.length hunks);
      List.iteri
        (fun hi hunk ->
          let kind, contents, move, chunks =
            match hunk with
            | Tool_patch.Add { contents; _ } -> (0, contents, None, [])
            | Tool_patch.Delete _ -> (1, "", None, [])
            | Tool_patch.Update { move_path; chunks; _ } -> (2, "", move_path, chunks)
          in
          Printf.printf "%s.h%d|%d|%s|%s|%d|%s|%d\n" tag hi kind
            (esc (Tool_patch.hunk_path hunk)) (esc contents)
            (match move with Some _ -> 1 | None -> 0)
            (esc (Option.value move ~default:"")) (List.length chunks);
          List.iteri (fun ci c -> show_chunk (Printf.sprintf "%s.h%d.c%d" tag hi ci) c) chunks)
        hunks

let show_diff tag (d : Tool_edit.file_diff) =
  Printf.printf "%s|%s|%d|%d|%s|%s\n" tag (esc d.file) d.additions d.deletions
    (Tool_edit.status_to_string d.status) (esc d.patch)

let err_of_code = function
  | 1 -> Unix.ENOENT | 2 -> Unix.ENOTDIR | 3 -> Unix.EISDIR | 4 -> Unix.EACCES
  | 5 -> Unix.EPERM | 6 -> Unix.EEXIST | 7 -> Unix.ENOSPC | 8 -> Unix.EROFS
  | 9 -> Unix.ELOOP | 10 -> Unix.ENAMETOOLONG | 11 -> Unix.EIO
  | 12 -> Unix.ENOTEMPTY | 13 -> Unix.EINVAL | 14 -> Unix.EXDEV
  | _ -> Unix.EIO

let rec mkdir_p d =
  if d = "" || d = "." || d = "/" then ()
  else if Sys.file_exists d then ()
  else (mkdir_p (Filename.dirname d); Unix.mkdir d 0o755)

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file path =
  let ic = open_in_bin path in
  let b = Buffer.create 256 in
  (try while true do Buffer.add_channel b ic 8192 done with End_of_file -> ());
  close_in ic;
  Buffer.contents b

let seed root entries =
  List.iter
    (fun (rel, kind, data, mode) ->
      let path = root ^ "/" ^ rel in
      match kind with
      | 2 -> mkdir_p path
      | 1 -> mkdir_p (Filename.dirname path); write_file path data; Unix.chmod path mode
      | 3 -> mkdir_p (Filename.dirname path); Unix.symlink data path
      | _ -> mkdir_p (Filename.dirname path); Unix.mkfifo path mode)
    entries;
  entries
  |> List.filter (fun (_, kind, _, _) -> kind = 2)
  |> List.sort (fun (a, _, _, _) (b, _, _, _) -> compare (String.length b) (String.length a))
  |> List.iter (fun (rel, _, _, mode) -> Unix.chmod (root ^ "/" ^ rel) mode)

let rec walk root dir acc =
  let names = Sys.readdir dir |> Array.to_list |> List.sort String.compare in
  List.fold_left
    (fun acc name ->
      let path = dir ^ "/" ^ name in
      let rel = String.sub path (String.length root + 1) (String.length path - String.length root - 1) in
      match (Unix.lstat path).Unix.st_kind with
      | Unix.S_DIR -> walk root path ((rel, "dir", "") :: acc)
      | Unix.S_LNK -> (rel, "link", Unix.readlink path) :: acc
      | Unix.S_REG -> (rel, "file", read_file path) :: acc
      | _ -> (rel, "other", "") :: acc)
    acc names

let fix_perms root =
  let rec go dir =
    (try Unix.chmod dir 0o755 with _ -> ());
    Array.iter
      (fun name ->
        let path = dir ^ "/" ^ name in
        match (Unix.lstat path).Unix.st_kind with
        | Unix.S_DIR -> go path
        | Unix.S_REG -> (try Unix.chmod path 0o644 with _ -> ())
        | _ -> ())
      (Sys.readdir dir)
  in
  go root

let rec rm_rf path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter (fun n -> rm_rf (path ^ "/" ^ n)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path

let dump_fs tag root =
  fix_perms root;
  let entries = walk root root [] |> List.sort (fun (a, _, _) (b, _, _) -> String.compare a b) in
  Printf.printf "%s|FS|%d\n" tag (List.length entries);
  List.iteri
    (fun i (rel, kind, data) ->
      Printf.printf "%s.fs%d|%s|%s|%s\n" tag i (esc rel) kind (esc data))
    entries

let show_req tag (r : Tool_edit.permission_request) =
  Printf.printf "%s|%s|%d\n" tag (esc r.action) (List.length r.resources);
  List.iteri (fun i x -> Printf.printf "%s.r%d|%s\n" tag i (esc x)) r.resources;
  List.iteri (fun i x -> Printf.printf "%s.s%d|%s\n" tag i (esc x)) r.save;
  (match r.metadata with
   | None -> Printf.printf "%s.meta|none\n" tag
   | Some pairs ->
       Printf.printf "%s.meta|%d\n" tag (List.length pairs);
       List.iteri (fun i (k, v) -> Printf.printf "%s.m%d|%s|%s\n" tag i (esc k) (esc v)) pairs);
  match r.files with
  | None -> Printf.printf "%s.files|none\n" tag
  | Some files ->
      Printf.printf "%s.files|%d\n" tag (List.length files);
      List.iteri (fun i d -> show_diff (Printf.sprintf "%s.f%d" tag i) d) files

let trace = ref []

let run_exec tag root cwd entries auth fmt patch =
  mkdir_p root;
  seed root entries;
  trace := [];
  let authorize (req : Tool_edit.permission_request) =
    trace := req :: !trace;
    let rec find = function
      | [] -> true
      | (a, r, d, m) :: rest ->
          if a = req.action && (r = "" || List.mem r req.resources) then
            match d with 0 -> true | 1 -> false | _ -> raise (Failure m)
          else find rest
    in
    find auth
  in
  let format_file path =
    let rec find = function
      | [] -> false
      | (p, k, arg, code) :: rest ->
          if p = path then
            match k with
            | 1 -> Tool_edit.write_whole path arg; true
            | 2 -> Tool_edit.write_whole path arg; false
            | 3 -> Unix.unlink path; true
            | 4 -> Unix.unlink path; false
            | 5 -> true
            | 6 -> raise (Sys_error arg)
            | 7 -> raise (Unix.Unix_error (err_of_code code, "open", path))
            | _ -> false
          else find rest
    in
    find fmt
  in
  let outcome =
    try
      match Tool_patch.execute ~cwd ~authorize ~format_file { Tool_patch.patch_text = patch } with
      | Ok res -> `Ok res
      | Error e -> `Error e
    with
    | Sys_error m -> `Raised ("Sys_error", m)
    | Unix.Unix_error (e, fn, a) -> `Raised ("Unix_error", Unix.error_message e ^ "|" ^ fn ^ "|" ^ a)
    | Invalid_argument m -> `Raised ("Invalid_argument", m)
    | Failure m -> `Raised ("Failure", m)
    | exn -> `Raised ("Other", Printexc.to_string exn)
  in
  (match outcome with
   | `Ok res ->
       Printf.printf "%s|RESULT|OK\n" tag;
       Printf.printf "%s|OUTPUT|%s\n" tag (esc res.Tool_patch.output);
       Printf.printf "%s|FILES|%d\n" tag (List.length res.files);
       List.iteri (fun i d -> show_diff (Printf.sprintf "%s.f%d" tag i) d) res.files
   | `Error e -> Printf.printf "%s|RESULT|ERROR|%s\n" tag (esc e)
   | `Raised (k, m) -> Printf.printf "%s|RESULT|RAISED|%s|%s\n" tag k (esc m));
  let reqs = List.rev !trace in
  Printf.printf "%s|TRACE|%d\n" tag (List.length reqs);
  List.iteri (fun i r -> show_req (Printf.sprintf "%s.t%d" tag i) r) reqs;
  let keys =
    match Tool_patch.parse patch with
    | Error _ -> []
    | Ok hunks ->
        let paths =
          List.concat_map
            (fun hunk ->
              (Tool_edit.resolve_target ~cwd (Tool_patch.hunk_path hunk)).absolute
              :: (match hunk with
                  | Tool_patch.Update { move_path = Some mv; _ } ->
                      [ (Tool_edit.resolve_target ~cwd mv).absolute ]
                  | _ -> []))
            hunks
        in
        List.sort_uniq String.compare (List.map File_mutation.key_of paths)
  in
  Printf.printf "%s|LOCK|%d\n" tag (List.length keys);
  List.iteri (fun i k -> Printf.printf "%s.l%d|%s|0\n" tag i (esc k)) keys;
  dump_fs tag root;
  rm_rf root

let () =
  Printf.printf "CONST|name|%s\n" (esc Tool_patch.name);
  Printf.printf "CONST|id|%s\n" (esc Tool_patch.id);
  Printf.printf "CONST|permission_action|%s\n" (esc Tool_patch.permission_action);
  Printf.printf "CONST|codemode|%s\n" (if Tool_patch.codemode then "true" else "false");
  Printf.printf "CONST|description|%s\n" (esc Tool_patch.description);
  Printf.printf "CONST|grammar|%s\n" (esc Tool_patch.grammar);
  Printf.printf "CONST|codemode_description|%s\n" (esc Tool_patch.codemode_description);
'''

def ocaml_str(x):
    return f'(unhex "{hx(x)}")'

def emit_oracle():
    out = [OCAML_HEAD]
    for tag, patch in PARSE:
        out.append(f'  show_parse "{tag}" {ocaml_str(patch)};')
    for tag, s in HEREDOC:
        out.append(f'  (let r = Tool_patch.strip_heredoc {ocaml_str(s)} in Printf.printf "{tag}|%d|%s\\n" (String.length r) (esc r));')
    for tag, s in TRIM:
        out.append(f'  ps "{tag}.trim" (Tool_patch.trim {ocaml_str(s)});')
        out.append(f'  ps "{tag}.trim_end" (Tool_patch.trim_end {ocaml_str(s)});')
    for tag, s in CP:
        out.append(f'  (let cps = Tool_edit.codepoints {ocaml_str(s)} in pi "{tag}" (List.length cps); List.iteri (fun i (cp, off, len) -> Printf.printf "{tag}.%d|%d|%d|%d\\n" i cp off len) cps);')
    for tag, s in BOMC:
        out.append(f'  (let (bom, text) = Tool_edit.split_bom {ocaml_str(s)} in pf "{tag}.split" bom; ps "{tag}.text" text);')
        out.append(f'  ps "{tag}.join1" (Tool_edit.join_bom {ocaml_str(s)} true);')
        out.append(f'  ps "{tag}.join0" (Tool_edit.join_bom {ocaml_str(s)} false);')
    for tag, s in UTF8C:
        out.append(f'  pb "{tag}.valid" (Tool_edit.is_valid_utf8 {ocaml_str(s)});')
        out.append(f'  ps "{tag}.lossy" (Tool_patch.decode_lossy {ocaml_str(s)});')
    for tag, s in NORM:
        out.append(f'  Printf.printf "{tag}|%s\\n" (String.concat "," (List.map string_of_int (Tool_patch.normalize_line {ocaml_str(s)})));')
    for tag, lines, pat, start, eof in SEEK:
        ls = "; ".join(ocaml_str(x) for x in lines)
        ps_ = "; ".join(ocaml_str(x) for x in pat)
        out.append(f'  pi "{tag}" (Tool_patch.seek [{ls}] [{ps_}] {start} {"true" if eof else "false"});')
    for tag, path, chunks, original in DERIVE:
        chs = []
        for ctx, eof, olds, news in chunks:
            ctxo = "None" if ctx is None else f"(Some {ocaml_str(ctx)})"
            ol = "; ".join(ocaml_str(x) for x in olds)
            nl = "; ".join(ocaml_str(x) for x in news)
            chs.append(f'{{ Tool_patch.old_lines = [{ol}]; new_lines = [{nl}]; change_context = {ctxo}; end_of_file = {"true" if eof else "false"} }}')
        out.append(f'  (match Tool_patch.derive {ocaml_str(path)} [{"; ".join(chs)}] {ocaml_str(original)} with Ok (content, bom) -> Printf.printf "{tag}|OK|%s|%d\\n" (esc content) (if bom then 1 else 0) | Error e -> Printf.printf "{tag}|ERROR|%s\\n" (esc e));')
    status_names = {0: "Tool_edit.Added", 1: "Tool_edit.Deleted", 2: "Tool_edit.Modified"}
    for tag, status, file, before, after in DIFF:
        out.append(f'  show_diff "{tag}" (Tool_edit.file_diff ~status:{status_names[status]} {ocaml_str(file)} {ocaml_str(before)} {ocaml_str(after)});')
    for tag, s in TRIMDIFF:
        out.append(f'  (try Printf.printf "{tag}|OK|%s\\n" (esc (Tool_patch.trim_diff {ocaml_str(s)})) with Invalid_argument m -> Printf.printf "{tag}|RAISED|%s\\n" (esc m));')
    for code, name in CAUSE:
        for sc in ["open", "stat"]:
            out.append(f'  ps "cause{code}.{sc}" (Tool_patch.cause_message Unix.{name} "{sc}" "/a/b c");')
    # resolve section
    rroot = ROOT + "/resolve"
    seeds = expand_seeds(RESOLVE_SEEDS)
    seed_lit = "; ".join(f'("{rel}", {kind}, {ocaml_str(data)}, {mode})' for rel, kind, data, mode in seeds)
    out.append(f'  mkdir_p "{rroot}"; seed "{rroot}" [{seed_lit}];')
    for tag, cwd_rel, path in RESOLVE:
        cwd = rroot + "/" + cwd_rel
        out.append(f'  (let t = Tool_edit.resolve_target ~cwd:"{cwd}" {ocaml_str(path)} in Printf.printf "{tag}|%s|%s|%d\\n" (esc t.absolute) (esc t.resource) (if t.external_ then 1 else 0); match Tool_edit.external_request t with None -> Printf.printf "{tag}.req|none\\n" | Some r -> show_req "{tag}.req" r);')
    out.append(f'  rm_rf "{rroot}";')
    for case in EXEC:
        tag = case["tag"]
        root = ROOT + "/" + tag
        cwd = root + "/proj"
        seeds = expand_seeds(case["seeds"])
        if not any(r == "proj" for r, _, _, _ in seeds):
            seeds = expand_seeds(case["seeds"] + [D("proj")])
        seed_lit = "; ".join(f'("{rel}", {kind}, {ocaml_str(data)}, {mode})' for rel, kind, data, mode in seeds)
        auth = case.get("auth", [])
        auth_lit = "; ".join(f'({ocaml_str(a)}, {ocaml_str(r)}, {d}, {ocaml_str(m)})' for a, r, d, m in auth)
        fmt = case.get("fmt", [])
        fmt_lit = "; ".join(f'("{root}/{rel}", {k}, {ocaml_str(arg)}, {code})' for rel, k, arg, code in fmt)
        out.append(f'  run_exec "{tag}" "{root}" "{cwd}" [{seed_lit}] [{auth_lit}] [{fmt_lit}] {ocaml_str(case["patch"])};')
    out.append("  ()\n")
    return "\n".join(out)

def sla_str(x):
    return f'hx("{hx(x)}")'

def sla_strs(xs):
    if len(xs) == 0: return "strs0()"
    if len(xs) == 1: return f"strs1({sla_str(xs[0])})"
    if len(xs) == 2: return f"strs2({sla_str(xs[0])}, {sla_str(xs[1])})"
    if len(xs) == 3: return f"strs3({sla_str(xs[0])}, {sla_str(xs[1])}, {sla_str(xs[2])})"
    if len(xs) == 4: return f"strs4({sla_str(xs[0])}, {sla_str(xs[1])}, {sla_str(xs[2])}, {sla_str(xs[3])})"
    if len(xs) == 5: return f"strs5({sla_str(xs[0])}, {sla_str(xs[1])}, {sla_str(xs[2])}, {sla_str(xs[3])}, {sla_str(xs[4])})"
    raise ValueError("strs>5")

SLA_HEAD = r'''
@import "../src/tool_patch.sla";

fn l(s: string) -> Str { return str_from_string(s); }
fn ns(n: i64) -> Str { return tp_i64_str(n); }
fn bs(b: bool) -> Str { if b { return l("true"); }; return l("false"); }
fn fs(b: bool) -> Str { if b { return l("1"); }; return l("0"); }

fn hx(s: string) -> Str {
    let src: Str = l(s);
    let out: Vec<u8> = Vec::new();
    let i: i64 = 0;
    while i + 1 < tp_len(src) {
        let hi: i64 = tp_byte(src, i);
        let lo: i64 = tp_byte(src, i + 1);
        let hv: i64 = 0;
        if hi >= 48 && hi <= 57 { hv = hi - 48; } else { hv = hi - 87; };
        let lv: i64 = 0;
        if lo >= 48 && lo <= 57 { lv = lo - 48; } else { lv = lo - 87; };
        out.push((hv * 16 + lv) as u8);
        i = i + 2;
    }
    return str_from_vec(out);
}

fn esc(s: Str) -> Str {
    let out: Vec<u8> = Vec::new();
    let i: i64 = 0;
    while i < tp_len(s) {
        let c: i64 = tp_byte(s, i);
        if c == 10 { out.push(92 as u8); out.push(110 as u8); }
        else if c == 13 { out.push(92 as u8); out.push(114 as u8); }
        else if c == 9 { out.push(92 as u8); out.push(116 as u8); }
        else if c == 92 { out.push(92 as u8); out.push(92 as u8); }
        else if c >= 32 && c < 127 { out.push(c as u8); }
        else {
            out.push(92 as u8);
            out.push(120 as u8);
            let hi: i64 = c / 16;
            let lo: i64 = c % 16;
            out.push((if hi < 10 { 48 + hi } else { 87 + hi }) as u8);
            out.push((if lo < 10 { 48 + lo } else { 87 + lo }) as u8);
        };
        i = i + 1;
    }
    return str_from_vec(out);
}

fn emit(s: Str) { str_println(s); }
fn ps(tag: Str, s: Str) { emit(tp_cat3(tag, l("|"), esc(s))); }
fn pi(tag: Str, i: i64) { emit(tp_cat3(tag, l("|"), ns(i))); }
fn pb(tag: Str, b: bool) { emit(tp_cat3(tag, l("|"), bs(b))); }
fn pflag(tag: Str, b: bool) { emit(tp_cat3(tag, l("|"), fs(b))); }

fn show_chunk(tag: Str, c: TpChunk) {
    emit(tp_cat4(tag, l("|"), fs(c.has_context), tp_cat4(l("|"), esc(c.context), l("|"), tp_cat4(fs(c.end_of_file), l("|"), ns(len(c.old_lines)), tp_cat3(l("|"), ns(len(c.new_lines)), l(""))))));
    let i: i64 = 0;
    while i < len(c.old_lines) {
        emit(tp_cat4(tp_cat3(tag, l(".o"), ns(i)), l("|"), ns(tp_len(c.old_lines[i])), tp_cat3(l("|"), esc(c.old_lines[i]), l(""))));
        i = i + 1;
    }
    i = 0;
    while i < len(c.new_lines) {
        emit(tp_cat4(tp_cat3(tag, l(".n"), ns(i)), l("|"), ns(tp_len(c.new_lines[i])), tp_cat3(l("|"), esc(c.new_lines[i]), l(""))));
        i = i + 1;
    }
}

fn show_parse(tag: Str, patch: Str) {
    let res: TpParseRes = tp_parse(patch);
    if !res.ok {
        emit(tp_cat3(tag, l("|ERROR|"), esc(res.error)));
        return;
    };
    emit(tp_cat3(tag, l("|OK|"), ns(len(res.hunks))));
    let hi: i64 = 0;
    while hi < len(res.hunks) {
        let h: TpHunk = res.hunks[hi];
        emit(tp_cat4(tp_cat3(tag, l(".h"), ns(hi)), l("|"), ns(h.kind), tp_cat4(l("|"), esc(h.path), l("|"), tp_cat4(esc(h.contents), l("|"), fs(h.has_move), tp_cat4(l("|"), esc(h.move_path), l("|"), ns(len(h.chunks)))))));
        let ci: i64 = 0;
        while ci < len(h.chunks) {
            show_chunk(tp_cat4(tag, l(".h"), ns(hi), tp_cat3(l(".c"), ns(ci), l(""))), h.chunks[ci]);
            ci = ci + 1;
        }
        hi = hi + 1;
    }
}

fn show_diff(tag: Str, d: TpFileDiff) {
    emit(tp_cat4(tag, l("|"), esc(d.file), tp_cat4(l("|"), ns(d.additions), l("|"), tp_cat4(ns(d.deletions), l("|"), tp_status_to_string(d.status), tp_cat3(l("|"), esc(d.patch), l(""))))));
}

fn strs1(a: Str) -> Vec<Str> { let v: Vec<Str> = Vec::new(); v.push(a); return v; }
fn strs2(a: Str, b: Str) -> Vec<Str> { let v: Vec<Str> = Vec::new(); v.push(a); v.push(b); return v; }
fn strs3(a: Str, b: Str, c: Str) -> Vec<Str> { let v: Vec<Str> = Vec::new(); v.push(a); v.push(b); v.push(c); return v; }
fn strs4(a: Str, b: Str, c: Str, d: Str) -> Vec<Str> { let v: Vec<Str> = Vec::new(); v.push(a); v.push(b); v.push(c); v.push(d); return v; }
fn strs5(a: Str, b: Str, c: Str, d: Str, e: Str) -> Vec<Str> { let v: Vec<Str> = Vec::new(); v.push(a); v.push(b); v.push(c); v.push(d); v.push(e); return v; }
fn strs0() -> Vec<Str> { return Vec::new(); }

fn chunk1(ctx: Str, has_ctx: bool, eof: bool, olds: Vec<Str>, news: Vec<Str>) -> TpChunk {
    return TpChunk { old_lines: olds, new_lines: news, has_context: has_ctx, context: ctx, end_of_file: eof };
}

fn chunks1(a: TpChunk) -> Vec<TpChunk> { let v: Vec<TpChunk> = Vec::new(); v.push(a); return v; }
fn chunks2(a: TpChunk, b: TpChunk) -> Vec<TpChunk> { let v: Vec<TpChunk> = Vec::new(); v.push(a); v.push(b); return v; }

fn show_heredoc(tag: Str, s: Str) {
    let r: Str = tp_strip_heredoc(s);
    emit(tp_cat4(tag, l("|"), ns(tp_len(r)), tp_cat3(l("|"), esc(r), l(""))));
}

fn show_cp(tag: Str, s: Str) {
    let cps: Vec<TpCp> = tp_codepoints(s);
    pi(tag, len(cps));
    let i: i64 = 0;
    while i < len(cps) {
        emit(tp_cat4(tp_cat3(tag, l("."), ns(i)), l("|"), ns(cps[i].cp), tp_cat4(l("|"), ns(cps[i].off), l("|"), ns(cps[i].len))));
        i = i + 1;
    }
}

fn show_bom(tag: Str, s: Str) {
    let sp: TpBom = tp_split_bom(s);
    pflag(tp_cat3(tag, l(".split"), l("")), sp.bom);
    ps(tp_cat3(tag, l(".text"), l("")), sp.text);
    ps(tp_cat3(tag, l(".join1"), l("")), tp_join_bom(s, true));
    ps(tp_cat3(tag, l(".join0"), l("")), tp_join_bom(s, false));
}

fn show_norm(tag: Str, s: Str) {
    let v: Vec<i64> = tp_normalize_line(s);
    let out: Str = str_empty();
    let i: i64 = 0;
    while i < len(v) {
        if i > 0 { out = str_cat(out, l(",")); };
        out = str_cat(out, ns(v[i]));
        i = i + 1;
    }
    emit(tp_cat3(tag, l("|"), out));
}

fn show_derive(tag: Str, path: Str, chunks: Vec<TpChunk>, original: Str) {
    let r: TpDeriveRes = tp_derive(path, &chunks, original);
    if r.ok {
        emit(tp_cat4(tag, l("|OK|"), esc(r.content), tp_cat3(l("|"), fs(r.bom), l(""))));
    } else {
        emit(tp_cat3(tag, l("|ERROR|"), esc(r.error)));
    };
}

fn show_seek(tag: Str, lines: Vec<Str>, pat: Vec<Str>, start: i64, eof: bool) {
    pi(tag, tp_seek(&lines, &pat, start, eof));
}

fn show_trimdiff(tag: Str, s: Str) {
    let r: TpTrimRes = tp_trim_diff(s);
    if r.raised {
        emit(tp_cat3(tag, l("|RAISED|String.sub / Bytes.sub"), l("")));
    } else {
        emit(tp_cat3(tag, l("|OK|"), esc(r.value)));
    };
}

fn fa_entry(path: Str, kind: i64, target: Str) -> FaFsEntry {
    let has_real: bool = kind != 3;
    let real: Str = path;
    if kind == 3 { real = str_empty(); };
    return FaFsEntry { path: path, kind: kind, target: target, has_real: has_real, real: real };
}

fn base_host() -> TpHost {
    let entries: Vec<TpFsEntry> = Vec::new();
    entries.push(TpFsEntry { path: l("/"), kind: 2, target: str_empty(), content: str_empty(), mode: 493 });
    entries.push(TpFsEntry { path: l("/tmp"), kind: 2, target: str_empty(), content: str_empty(), mode: 511 });
    entries.push(TpFsEntry { path: l("/tmp/tp_ab2_root"), kind: 2, target: str_empty(), content: str_empty(), mode: 511 });
    entries.push(TpFsEntry { path: l("/tmp/tp_ab2_root/home"), kind: 2, target: str_empty(), content: str_empty(), mode: 511 });
    let fa: Vec<FaFsEntry> = Vec::new();
    fa.push(fa_entry(l("/"), 2, str_empty()));
    fa.push(fa_entry(l("/tmp"), 2, str_empty()));
    fa.push(fa_entry(l("/tmp/tp_ab2_root"), 2, str_empty()));
    fa.push(fa_entry(l("/tmp/tp_ab2_root/home"), 2, str_empty()));
    return TpHost {
        fs: TpFs { entries: entries, scripts: Vec::new() }, auth_rules: Vec::new(),
        fmt_rules: Vec::new(), trace: Vec::new(), fa_entries: fa,
        home: l("/tmp/tp_ab2_root/home"),
        lock_state: file_mutation_lock_state_new(), thread_id: 1,
    };
}

fn add_entry(host: TpHost, path: Str, kind: i64, target: Str, content: Str, mode: i64) -> TpHost {
    let out: TpHost = host;
    out.fs.entries.push(TpFsEntry { path: path, kind: kind, target: target, content: content, mode: mode });
    out.fa_entries.push(fa_entry(path, kind, target));
    return out;
}

fn add_auth(host: TpHost, action: Str, resource: Str, decision: i64, msg: Str) -> TpHost {
    let out: TpHost = host;
    out.auth_rules.push(TpAuthRule { action: action, resource: resource, decision: decision, msg: msg });
    return out;
}

fn add_fmt(host: TpHost, path: Str, kind: i64, arg: Str, code: i64) -> TpHost {
    let out: TpHost = host;
    out.fmt_rules.push(TpFmtRule { path: path, kind: kind, arg: arg, code: code });
    return out;
}

fn show_req(tag: Str, r: TpPermReq) {
    emit(tp_cat4(tag, l("|"), esc(r.action), tp_cat3(l("|"), ns(len(r.resources)), l(""))));
    let i: i64 = 0;
    while i < len(r.resources) {
        emit(tp_cat3(tp_cat3(tag, l(".r"), ns(i)), l("|"), esc(r.resources[i])));
        i = i + 1;
    }
    i = 0;
    while i < len(r.save) {
        emit(tp_cat3(tp_cat3(tag, l(".s"), ns(i)), l("|"), esc(r.save[i])));
        i = i + 1;
    }
    if !r.has_metadata {
        emit(tp_cat3(tag, l(".meta|none"), l("")));
    } else {
        emit(tp_cat3(tag, l(".meta|"), ns(len(r.metadata))));
        i = 0;
        while i < len(r.metadata) {
            emit(tp_cat4(tp_cat3(tag, l(".m"), ns(i)), l("|"), esc(r.metadata[i].k), tp_cat3(l("|"), esc(r.metadata[i].v), l(""))));
            i = i + 1;
        }
    };
    if !r.has_files {
        emit(tp_cat3(tag, l(".files|none"), l("")));
    } else {
        emit(tp_cat3(tag, l(".files|"), ns(len(r.files))));
        i = 0;
        while i < len(r.files) {
            show_diff(tp_cat3(tag, l(".f"), ns(i)), r.files[i]);
            i = i + 1;
        }
    };
}

fn show_resolve(host: TpHost, tag: Str, cwd: Str, path: Str) {
    let t: TpTarget = tp_resolve_target(&host, cwd, path);
    emit(tp_cat4(tag, l("|"), esc(t.absolute), tp_cat4(l("|"), esc(t.resource), l("|"), fs(t.external_))));
    let opt: TpPermOpt = tp_external_request(&t, false, Vec::new());
    if !opt.has {
        emit(tp_cat3(tag, l(".req|none"), l("")));
    } else {
        show_req(tp_cat3(tag, l(".req"), l("")), opt.req);
    };
}

fn tp_str_compare(a: Str, b: Str) -> i64 {
    let n: i64 = tp_len(a);
    if tp_len(b) < n { n = tp_len(b); };
    let i: i64 = 0;
    while i < n {
        if tp_byte(a, i) != tp_byte(b, i) { return tp_byte(a, i) - tp_byte(b, i); };
        i = i + 1;
    }
    return tp_len(a) - tp_len(b);
}

struct FsRow {
    rel: Str,
    kind: Str,
    data: Str,
}

fn dump_fs(tag: Str, fs: TpFs, root: Str) {
    let prefix: Str = str_cat(root, l("/"));
    let rows: Vec<FsRow> = Vec::new();
    let i: i64 = 0;
    while i < len(fs.entries) {
        let path: Str = fs.entries[i].path;
        if tp_starts_with(path, prefix) {
            let rel: Str = tp_sub(path, tp_len(prefix), tp_len(path) - tp_len(prefix));
            let kind: Str = l("other");
            let data: Str = str_empty();
            if fs.entries[i].kind == 1 { kind = l("file"); data = fs.entries[i].content; }
            else if fs.entries[i].kind == 2 { kind = l("dir"); }
            else if fs.entries[i].kind == 3 { kind = l("link"); data = fs.entries[i].target; };
            rows.push(FsRow { rel: rel, kind: kind, data: data });
        };
        i = i + 1;
    }
    let swapped: bool = true;
    while swapped {
        swapped = false;
        let j: i64 = 0;
        while j < len(rows) - 1 {
            if tp_str_compare(rows[j].rel, rows[j + 1].rel) > 0 {
                let tmp: FsRow = rows[j];
                rows[j] = rows[j + 1];
                rows[j + 1] = tmp;
                swapped = true;
            };
            j = j + 1;
        }
    }
    emit(tp_cat3(tag, l("|FS|"), ns(len(rows))));
    i = 0;
    while i < len(rows) {
        emit(tp_cat4(tp_cat3(tag, l(".fs"), ns(i)), l("|"), esc(rows[i].rel), tp_cat4(l("|"), rows[i].kind, l("|"), esc(rows[i].data))));
        i = i + 1;
    }
}

fn raised_kind_name(k: i64) -> Str {
    if k == 0 { return l("Sys_error"); };
    if k == 1 { return l("Unix_error"); };
    if k == 2 { return l("Invalid_argument"); };
    return l("Failure");
}

fn run_exec(tag: Str, host: TpHost, root: Str, cwd: Str, patch: Str) {
    let res: TpExecRes = tp_execute(host, cwd, patch);
    if res.kind == 0 {
        emit(tp_cat3(tag, l("|RESULT|OK"), l("")));
        emit(tp_cat3(tag, l("|OUTPUT|"), esc(res.output)));
        emit(tp_cat3(tag, l("|FILES|"), ns(len(res.files))));
        let i: i64 = 0;
        while i < len(res.files) {
            show_diff(tp_cat3(tag, l(".f"), ns(i)), res.files[i]);
            i = i + 1;
        }
    } else if res.kind == 1 {
        emit(tp_cat3(tag, l("|RESULT|ERROR|"), esc(res.error)));
    } else {
        emit(tp_cat4(tag, l("|RESULT|RAISED|"), raised_kind_name(res.raised_kind), tp_cat3(l("|"), esc(res.raised_msg), l(""))));
    };
    emit(tp_cat3(tag, l("|TRACE|"), ns(len(res.trace))));
    let i: i64 = 0;
    while i < len(res.trace) {
        show_req(tp_cat3(tag, l(".t"), ns(i)), res.trace[i]);
        i = i + 1;
    }
    emit(tp_cat3(tag, l("|LOCK|"), ns(len(res.lock_keys))));
    i = 0;
    while i < len(res.lock_keys) {
        emit(tp_cat4(tp_cat3(tag, l(".l"), ns(i)), l("|"), esc(res.lock_keys[i]), tp_cat3(l("|"), ns(res.lock_depths[i]), l(""))));
        i = i + 1;
    }
    dump_fs(tag, res.fs, root);
}

fn part_const() {
    emit(tp_cat3(l("CONST|name|"), esc(tp_name()), l("")));
    emit(tp_cat3(l("CONST|id|"), esc(tp_id()), l("")));
    emit(tp_cat3(l("CONST|permission_action|"), esc(tp_permission_action()), l("")));
    emit(tp_cat3(l("CONST|codemode|"), bs(tp_codemode()), l("")));
    emit(tp_cat3(l("CONST|description|"), esc(tp_description()), l("")));
    emit(tp_cat3(l("CONST|grammar|"), esc(tp_grammar()), l("")));
    emit(tp_cat3(l("CONST|codemode_description|"), esc(tp_codemode_description()), l("")));
}
'''



def host_builder_fns(name, entries):
    fns = []
    chunks = [entries[i:i+4] for i in range(0, len(entries), 4)] or [[]]
    for ci, chunk in enumerate(chunks):
        if ci == 0:
            fns.append(f"fn {name}_{ci}() -> TpHost {{")
            fns.append("    let host: TpHost = base_host();")
        else:
            fns.append(f"fn {name}_{ci}() -> TpHost {{")
            fns.append(f"    let host: TpHost = {name}_{ci-1}();")
        for path, kind, target, content, mode in chunk:
            fns.append(f'    host = add_entry(host, l("{path}"), {kind}, {sla_str(target)}, {sla_str(content)}, {mode});')
        fns.append("    return host;")
        fns.append("}")
    fns.append(f"fn {name}() -> TpHost {{ return {name}_{len(chunks)-1}(); }}")
    return fns

def emit_harness():
    out = [SLA_HEAD]
    for tag, patch in PARSE:
        out.append(f'    show_parse(l("{tag}"), {sla_str(patch)});')
    for tag, s in HEREDOC:
        out.append(f'    show_heredoc(l("{tag}"), {sla_str(s)});')
    for tag, s in TRIM:
        out.append(f'    ps(l("{tag}.trim"), tp_trim({sla_str(s)}));')
        out.append(f'    ps(l("{tag}.trim_end"), tp_trim_end({sla_str(s)}));')
    for tag, s in CP:
        out.append(f'    show_cp(l("{tag}"), {sla_str(s)});')
    for tag, s in BOMC:
        out.append(f'    show_bom(l("{tag}"), {sla_str(s)});')
    for tag, s in UTF8C:
        out.append(f'    pb(l("{tag}.valid"), tp_is_valid_utf8({sla_str(s)}));')
        out.append(f'    ps(l("{tag}.lossy"), tp_decode_lossy({sla_str(s)}));')
    for tag, s in NORM:
        out.append(f'    show_norm(l("{tag}"), {sla_str(s)});')
    for tag, lines, pat, start, eof in SEEK:
        out.append(f'    show_seek(l("{tag}"), {sla_strs(lines)}, {sla_strs(pat)}, {start}, {"true" if eof else "false"});')
    for tag, path, chunks, original in DERIVE:
        chs = []
        for ctx, eof, olds, news in chunks:
            chs.append(f'chunk1({sla_str(ctx or "")}, {"true" if ctx is not None else "false"}, {"true" if eof else "false"}, {sla_strs(olds)}, {sla_strs(news)})')
        chv = f"chunks1({chs[0]})" if len(chs) == 1 else f"chunks2({chs[0]}, {chs[1]})"
        out.append(f'    show_derive(l("{tag}"), {sla_str(path)}, {chv}, {sla_str(original)});')
    for tag, status, file, before, after in DIFF:
        out.append(f'    show_diff(l("{tag}"), tp_file_diff({status}, {sla_str(file)}, {sla_str(before)}, {sla_str(after)}));')
    for tag, s in TRIMDIFF:
        out.append(f'    show_trimdiff(l("{tag}"), {sla_str(s)});')
    for code, name in CAUSE:
        for sc in ["open", "stat"]:
            out.append(f'    ps(l("cause{code}.{sc}"), tp_cause_message({code}, tp_strerror({code}), l("{sc}"), l("/a/b c")));')
    rroot = ROOT + "/resolve"
    case_fns = []
    entries = [(rroot, 2, "", "", 493)]
    for rel, kind, data, mode in expand_seeds(RESOLVE_SEEDS):
        entries.append((f"{rroot}/{rel}", kind, data if kind == 3 else "", data if kind == 1 else "", mode))
    case_fns.extend(host_builder_fns("resolve_host", entries))
    for ci in range(0, len(RESOLVE), 5):
        case_fns.append(f"fn resolve_cases_{ci // 5}() {{")
        case_fns.append("    let host: TpHost = resolve_host();")
        for tag, cwd_rel, path in RESOLVE[ci:ci+5]:
            cwd = rroot + "/" + cwd_rel
            case_fns.append(f'    show_resolve(host, l("{tag}"), l("{cwd}"), {sla_str(path)});')
        case_fns.append("}")
        out.append(f"    resolve_cases_{ci // 5}();")
    for case in EXEC:
        tag = case["tag"]
        root = ROOT + "/" + tag
        cwd = root + "/proj"
        seeds = expand_seeds(case["seeds"])
        if not any(r == "proj" for r, _, _, _ in seeds):
            seeds = expand_seeds(case["seeds"] + [D("proj")])
        entries = [(root, 2, "", "", 493)]
        for rel, kind, data, mode in seeds:
            entries.append((f"{root}/{rel}", kind, data if kind == 3 else "", data if kind == 1 else "", mode))
        case_fns.extend(host_builder_fns(f"case_{tag}_host", entries))
        case_fns.append(f"fn case_{tag}() {{")
        case_fns.append(f"    let host: TpHost = case_{tag}_host();")
        for a, r, d, m in case.get("auth", []):
            case_fns.append(f'    host = add_auth(host, {sla_str(a)}, {sla_str(r)}, {d}, {sla_str(m)});')
        for rel, k, arg, code in case.get("fmt", []):
            case_fns.append(f'    host = add_fmt(host, l("{root}/{rel}"), {k}, {sla_str(arg)}, {code});')
        case_fns.append(f'    run_exec(l("{tag}"), host, l("{root}"), l("{cwd}"), {sla_str(case["patch"])});')
        case_fns.append("}")
        out.append(f"    case_{tag}();")
    body_lines = out[1:]
    parts = []
    calls = []
    for pi in range(0, len(body_lines), 30):
        parts.append(f"fn part_{pi // 30}() {{")
        parts.extend(body_lines[pi:pi+30])
        parts.append("}")
        calls.append(f"    part_{pi // 30}();")
    main_fn = ["fn main() {", "    part_const();"] + calls + ["}"]
    return "\n".join([out[0]] + case_fns + parts + main_fn)

if __name__ == "__main__":
    with open(os.path.join(HERE, "tool_patch_oracle.ml"), "w") as f:
        f.write(emit_oracle())
    with open(os.path.join(HERE, "tool_patch_harness.sla"), "w") as f:
        f.write(emit_harness())
    print("generated")
