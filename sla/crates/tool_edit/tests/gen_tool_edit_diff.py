#!/usr/bin/env python3
"""Generate oracle_tool_edit.ml + tool_edit_harness.sla from one
shared case table, so both sides run identical cases.

Usage: python3 gen_tool_edit_diff.py   (writes next to itself)
"""
import os
import random

ROOT = "/tmp/te_objdiff_root"
HERE = os.path.dirname(os.path.abspath(__file__))


def B(s):
    return s.encode("utf-8") if isinstance(s, str) else s


def sla_str(b):
    b = B(b)
    if all(32 <= c <= 126 and c not in (34, 92) for c in b):
        return 'te_s("%s")' % b.decode("ascii")
    return 'h_b("%s")' % b.hex()


def ml_str(b):
    b = B(b)
    out = []
    for c in b:
        if c == 34:
            out.append('\\"')
        elif c == 92:
            out.append("\\\\")
        elif c == 10:
            out.append("\\n")
        elif c == 13:
            out.append("\\r")
        elif c == 9:
            out.append("\\t")
        elif 32 <= c <= 126:
            out.append(chr(c))
        else:
            out.append("\\x%02x" % c)
    return '"%s"' % "".join(out)


def sla_bool(v):
    return "true" if v else "false"


def ml_bool(v):
    return "true" if v else "false"


# ----------------------------------------------------------------
# Pure (no host) cases. Each entry: (kind, label, args...)
# ----------------------------------------------------------------
BOM = b"\xef\xbb\xbf"
NBSP = " "
IDEO = "　"
LQ, RQ = "‘", "’"
LDQ, RDQ = "“", "”"
EMDASH, ENDASH, MINUS = "—", "–", "−"

PURE = [
    ("ident", "ident"),
    # starts_with / replace_all / count_occurrences
    ("starts_with", "sw1", "hello", "he"),
    ("starts_with", "sw2", "hello", ""),
    ("starts_with", "sw3", "he", "hello"),
    ("starts_with", "sw4", "", ""),
    ("starts_with", "sw5", "héllo", "hé"),
    ("replace_all", "ra1", "aaa", "aa", "b"),
    ("replace_all", "ra2", "abcabc", "abc", "x"),
    ("replace_all", "ra3", "abc", "", "x"),
    ("replace_all", "ra4", "", "a", "b"),
    ("replace_all", "ra5", "a\r\nb\r\n", "\r\n", "\n"),
    ("replace_all", "ra6", "aaaa", "a", "aa"),
    ("count", "co1", "aaa", "aa"),
    ("count", "co2", "abc", ""),
    ("count", "co3", "", "a"),
    ("count", "co4", "ababab", "ab"),
    # trim_end / trim
    ("trim_end", "te1", "abc  \t\r\n"),
    ("trim_end", "te2", "abc" + NBSP),
    ("trim_end", "te3", "abc" + IDEO + NBSP + " "),
    ("trim_end", "te4", "abc" + BOM.decode("utf-8")),
    ("trim_end", "te5", "   "),
    ("trim_end", "te6", "a b"),
    ("trim_end", "te7", "abc\x0b\x0c"),
    ("trim_end", "te8", "abc" + NBSP + "x"),
    ("trim", "tr1", "  abc \t\n"),
    ("trim", "tr2", "\x0cabc\x0c"),
    ("trim", "tr3", NBSP + "abc" + NBSP),
    ("trim", "tr4", ""),
    ("trim", "tr5", " \t\r\n\x0c"),
    # is_valid_utf8
    ("valid_utf8", "vu1", "héllo wörld"),
    ("valid_utf8", "vu2", b"\xff\xfe"),
    ("valid_utf8", "vu3", b"\xc0\x80"),
    ("valid_utf8", "vu4", b"\xc2"),
    ("valid_utf8", "vu5", b"\xe0\x80\x80"),
    ("valid_utf8", "vu6", b"\xe0\xa0\x80"),
    ("valid_utf8", "vu7", b"\xed\xa0\x80"),
    ("valid_utf8", "vu8", b"\xed\x9f\xbf"),
    ("valid_utf8", "vu9", b"\xf0\x80\x80\x80"),
    ("valid_utf8", "vu10", b"\xf0\x90\x80\x80"),
    ("valid_utf8", "vu11", b"\xf4\x90\x80\x80"),
    ("valid_utf8", "vu12", b"\xf4\x8f\xbf\xbf"),
    ("valid_utf8", "vu13", b"\xf5\x80\x80\x80"),
    ("valid_utf8", "vu14", b"a\x80b"),
    ("valid_utf8", "vu15", ""),
    ("valid_utf8", "vu16", b"\xef\xbb\xbfabc"),
    # codepoints
    ("codepoints", "cp1", "aé€\U0001f600b"),
    ("codepoints", "cp2", b"\xffa\xc3"),
    ("codepoints", "cp3", ""),
    ("codepoints", "cp4", b"\xe2\x82"),
    # BOM
    ("bom_split", "bs1", BOM + b"abc"),
    ("bom_split", "bs2", BOM + BOM + b"abc"),
    ("bom_split", "bs3", b"abc"),
    ("bom_split", "bs4", BOM),
    ("bom_join", "bj1", b"abc", True),
    ("bom_join", "bj2", BOM + b"abc", False),
    ("bom_join", "bj3", BOM + BOM + b"abc", True),
    ("bom_join", "bj4", b"", True),
    # normalize
    ("normalize_cp", "nc1", 0x2018),
    ("normalize_cp", "nc2", 0x201D),
    ("normalize_cp", "nc3", 0x2014),
    ("normalize_cp", "nc4", 0x2212),
    ("normalize_cp", "nc5", 0x00A0),
    ("normalize_cp", "nc6", 0x3000),
    ("normalize_cp", "nc7", 0x41),
    ("normalize_cp", "nc8", 0x200B),
    ("normalize", "nm1", LQ + "hi" + RQ + " " + EMDASH + NBSP + "x"),
    ("normalize", "nm2", "plain"),
    ("normalize", "nm3", LDQ + "q" + RDQ + ENDASH + MINUS),
    # find_occurrences
    ("find_occ", "fo1", "aaa", "aa"),
    ("find_occ", "fo2", "abc", ""),
    ("find_occ", "fo3", "abcabc", "bc"),
    ("find_occ", "fo4", "", "a"),
    # find_unicode_occurrences
    ("find_uni", "fu1", "say " + LQ + "hi" + RQ + " ok", "'hi'"),
    ("find_uni", "fu2", "a" + EMDASH + "b a-b", "a-b"),
    ("find_uni", "fu3", "x" + NBSP + "y", "x y"),
    ("find_uni", "fu4", "abc", ""),
    ("find_uni", "fu5", "héllo", "llo"),
    ("find_uni", "fu6", "aaaa", "aa"),
    # find_line_occurrences
    ("find_line", "fl1", "one  \ntwo\t\nthree\n", "one\ntwo\n"),
    ("find_line", "fl2", "one\ntwo", "one\ntwo"),
    ("find_line", "fl3", "one\ntwo", "one\ntwo\n"),
    ("find_line", "fl4", "a\r\nb\r\n", "a\nb\n"),
    ("find_line", "fl5", "x\nx\nx\n", "x\nx\n"),
    ("find_line", "fl6", "one\ntwo\n", ""),
    ("find_line", "fl7", "one\ntwo\n", "\n"),
    ("find_line", "fl8", "  ind\nnext\n", "  ind  \nnext"),
    ("find_line", "fl9", "a" + NBSP + "\nb\n", "a\nb\n"),
    ("find_line", "fl10", "only", "only"),
    ("find_line", "fl11", "a\nb\nc\na\nb\n", "a\nb"),
    # has_bare_lf / line_ending
    ("bare_lf", "bl1", "a\r\nb\n"),
    ("bare_lf", "bl2", "a\r\nb\r\n"),
    ("bare_lf", "bl3", "\n"),
    ("bare_lf", "bl4", "abc"),
    ("bare_lf", "bl5", "\r\n"),
    ("line_ending", "le1", "a\nb\n", "\r\n"),
    ("line_ending", "le2", "a\r\nb\r\n", "\n"),
    ("line_ending", "le3", "a\r\nb\n", "\n"),
    ("line_ending", "le4", "a\r\nb\n", "\r\n"),
    ("line_ending", "le5", "abc", "\r\n"),
    ("line_ending", "le6", "a\rb\r", "\n"),
    ("line_ending", "le7", "a\r\nb\r\nc\n", "\n"),
    ("line_ending", "le8", "", "\r\n"),
    # align_lines
    ("align", "al1", ["a", "b", "c"], ["a", "x", "c"]),
    ("align", "al2", ["a", "b"], ["x", "y", "z"]),
    ("align", "al3", [], ["a"]),
    ("align", "al4", ["a"], []),
    ("align", "al5", ["a", "a", "b"], ["a", "b", "a"]),
    ("align", "al6", ["x", "a", "b", "c"], ["a", "b", "y", "c", "z"]),
    # with_region_endings
    ("region", "re1", "a\r\nb\r\n", "x\ny\n", "\n"),
    ("region", "re2", "a\nb\n", "x\ny\n", "\r\n"),
    ("region", "re3", "a\r\nb\nc\r\n", "a\nB\nc\n", "\n"),
    ("region", "re4", "single", "x\ny", "\r\n"),
    ("region", "re5", "single", "x\ny", "\n"),
    ("region", "re6", "a\r\nb\n", "new1\nnew2\nnew3\n", "\r\n"),
    ("region", "re7", "a\nb\r\n", "a\nb\nc", "\n"),
    ("region", "re8", "a\r\nb\r\n", "same", "\n"),
    ("region", "re9", "keep\r\nchg\nkeep2\r\n", "keep\nCHG\nkeep2\n", "\n"),
    # match_view
    ("match_view", "mv1", "a\r\nb\r\nc\r\n", "b", "B"),
    ("match_view", "mv2", "a\r\nb\nc\r\n", "b\nc", "B\nC"),
    ("match_view", "mv3", "plain text here", "text", "TEXT"),
    ("match_view", "mv4", "say " + LQ + "hi" + RQ + "\n", "'hi'", "'bye'"),
    ("match_view", "mv5", "one  \ntwo\n", "one\ntwo", "1\n2"),
    ("match_view", "mv6", "a\r\nb\r\n", "a\r\nb", "x\ny"),
    ("match_view", "mv7", "x\rx\r\n", "x", "y"),
    ("match_view", "mv8", "no match", "zzz", "q"),
    ("match_view", "mv9", "dup dup dup", "dup", "D"),
    ("match_view", "mv10", "a\nb\r\nc\nd\r\n", "b\nc", "B\nC"),
    # miss_hint
    ("miss_hint", "mh1", "alpha\nbeta\ngamma\n", "beta\ndelta", "x"),
    ("miss_hint", "mh2", "the quick brown fox jumps over\nsecond line\n",
     "zzz", "the quick brown fox jumps over"),
    ("miss_hint", "mh3", "one\ntwo\nthree\nfour\n", "two\nthreeX", "y"),
    ("miss_hint", "mh4", "aaa\nbbb\n", "ccc\nddd", "y"),
    ("miss_hint", "mh5", "  spaced   out  \nnext\n", "spaced out\nnext", "y"),
    ("miss_hint", "mh6", "\n".join("line%d" % i for i in range(30)) + "\n",
     "line5\nline6X\nline7", "y"),
    ("miss_hint", "mh7", "x" * 250 + "\nshort\n", "x" * 250 + "y\nshort", "y"),
    ("miss_hint", "mh8", "héllo wörld\nfoo\n", "héllo wörldX\nfoo", "y"),
    ("miss_hint", "mh9", "a\r\nb\r\nc\r\n", "bX\nc", "y"),
    # diff_lines / diff_ops / slices
    ("diff_lines", "dl1", "a\nb\nc"),
    ("diff_lines", "dl2", ""),
    ("diff_lines", "dl3", "\n"),
    ("diff_lines", "dl4", "a\n\n"),
    ("diff_ops", "do1", ["a\n", "b\n", "c\n"], ["a\n", "x\n", "c\n"]),
    ("diff_ops", "do2", [], ["a\n"]),
    ("diff_ops", "do3", ["a\n"], []),
    ("diff_ops", "do4", ["a\n", "a\n", "b\n"], ["a\n", "b\n", "a\n"]),
    ("diff_ops", "do5", ["x"], ["x"]),
    ("diff_ops", "do6", ["a\n", "b\n", "c\n", "d\n"], ["b\n", "d\n", "e\n"]),
    ("slices", "sl1", "ab\ncd\nef"),
    ("slices", "sl2", ""),
    ("slice_eq", "se1", "ab\ncd\n", "xy\ncd\n", 1, 1),
    ("slice_eq", "se2", "ab\ncd\n", "xy\nce\n", 1, 1),
    ("slice_eq", "se3", "ab\n", "abc\n", 0, 0),
    # patch header / range
    ("patch_header", "ph1", "src/main.ml"),
    ("patch_header", "ph2", ""),
    ("range_text", "rt1", 3, 1),
    ("range_text", "rt2", 3, 0),
    ("range_text", "rt3", 0, 5),
    # structured_patch
    ("structured", "sp1", "f", "a\nb\nc\n", "a\nx\nc\n"),
    ("structured", "sp2", "f", "a\nb\nc\n", "a\nb\nc\n"),
    ("structured", "sp3", "f", "1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n",
     "1\n2\n3\n4\nX\n6\n7\n8\n9\n10\n"),
    ("structured", "sp4", "f",
     "\n".join(str(i) for i in range(1, 31)) + "\n",
     "\n".join(("X" if i == 3 else "Y" if i == 25 else str(i))
               for i in range(1, 31)) + "\n"),
    ("structured", "sp5", "f", "a\nb", "a\nc"),
    ("structured", "sp6", "f", "a\nb\n", "a\nb"),
    ("structured", "sp7", "f", "a\n", "b\nc\nd\n"),
    ("structured", "sp8", "f", "x\ny\nz\n", "x\nz\n"),
    ("structured", "sp9", "f", "\n".join("l%d" % i for i in range(20)) + "\n",
     "\n".join("l%d" % i for i in range(20) if i not in (5, 14)) + "\n"),
    ("structured", "sp10", "dir/f.txt", "same\n", "same\nmore\n"),
    # whole_diff / file_diff
    ("whole", "wd1", "f", "", "a\nb\n", "added"),
    ("whole", "wd2", "f", "a\nb\n", "", "deleted"),
    ("whole", "wd3", "f", "", "", "added"),
    ("whole", "wd4", "f", "", "no-newline", "added"),
    ("whole", "wd5", "f", "one", "", "deleted"),
    ("whole", "wd6", "f", "", "\n", "added"),
    ("whole", "wd7", "f", "a\n\nb\n", "", "modified"),
    ("file_diff", "fd1", "modified", "f", "a\n", "b\n"),
    ("file_diff", "fd2", "added", "f", "", "x\ny"),
    ("file_diff", "fd3", "deleted", "f", "x\ny\n", ""),
    ("file_diff", "fd4", "modified", "f", "", ""),
    ("denied", "dn1", "edit"),
    ("denied", "dn2", "external_directory"),
    ("utf8_lossy", "ul1", BOM + b"abc"),
    ("utf8_lossy", "ul2", b"a\xffb"),
    ("utf8_lossy", "ul3", b"\xc0\x80"),
    ("utf8_lossy", "ul4", b"\xed\xa0\x80x"),
    ("utf8_lossy", "ul5", "héllo"),
    ("utf8_lossy", "ul6", b"\xe2\x82"),
    ("utf8_lossy", "ul7", BOM + BOM + b"a"),
    ("dirname", "dr1", "/a/b/c"),
    ("dirname", "dr2", "/a"),
    ("dirname", "dr3", "a/b"),
    ("dirname", "dr4", "a"),
    ("dirname", "dr5", "/"),
]

# Seeded random diff/match cases.
_rng = random.Random(20261220)
_pool = ["a\n", "b\n", "c\n", "a\n", "x\n", "\n", "long line here\n", "b\n"]
for _i in range(24):
    _na = _rng.randrange(0, 14)
    _nb = _rng.randrange(0, 14)
    _before = "".join(_rng.choice(_pool) for _ in range(_na))
    _after = "".join(_rng.choice(_pool) for _ in range(_nb))
    if _rng.random() < 0.3 and _before.endswith("\n"):
        _before = _before[:-1]
    if _rng.random() < 0.3 and _after.endswith("\n"):
        _after = _after[:-1]
    PURE.append(("structured", "rsp%d" % _i, "f", _before, _after))
    PURE.append(("diff_ops_text", "rdo%d" % _i, _before, _after))
for _i in range(12):
    _lines = [_rng.choice(["alpha", "beta", "gamma", "delta", "x", ""])
              for _ in range(_rng.randrange(1, 8))]
    _ending = _rng.choice(["\n", "\r\n"])
    _src = _ending.join(_lines) + _rng.choice(["", _ending])
    _old = _rng.choice(_lines) if _lines else "x"
    PURE.append(("match_view", "rmv%d" % _i, _src, _old, "REPL\ntwo"))
for _i in range(8):
    _before = [_rng.choice(["a", "b", "c", "d"]) for _ in range(_rng.randrange(0, 7))]
    _after = [_rng.choice(["a", "b", "c", "d"]) for _ in range(_rng.randrange(0, 7))]
    PURE.append(("align", "ral%d" % _i, _before, _after))
# Big structured patch: common prefix/suffix trim + one change.
_big_before = "".join("line %d\n" % i for i in range(600))
_big_after = _big_before.replace("line 300\n", "line 300 changed\n")
PURE.append(("structured", "big1", "big.txt", _big_before, _big_after))
# Past the product threshold: remove-all/add-all middle.
_thr_before = "".join("a%d\n" % i for i in range(4100))
_thr_after = "".join("b%d\n" % i for i in range(4100))
PURE.append(("structured", "thr1", "thr.txt", _thr_before, _thr_after))



PURE += [
    ("find_line", "fl12", "a\nb\n", ""),
    ("find_line", "fl13", "a\n\nb\n", "\n\n"),
    ("find_line", "fl14", "\n\n", "\n\n"),
    ("match_view", "mv11", "abc", "", "x"),
    ("structured", "sp11", "f", "", "a\nb\n"),
    ("structured", "sp12", "f", "a\nb\n", ""),
    ("structured", "sp13", "f",
     "\n".join("l%d" % i for i in range(20)) + "\n",
     "\n".join(("X" if i in (2, 11) else "l%d" % i) for i in range(20)) + "\n"),
    ("structured", "sp14", "f",
     "\n".join("l%d" % i for i in range(20)) + "\n",
     "\n".join(("X" if i in (2, 12) else "l%d" % i) for i in range(20)) + "\n"),
    ("whole", "wd8", "f", "", "\n\n", "added"),
    ("trim_end", "te9", b"abc\xc2"),
    ("trim_end", "te10", b"abc\xe3\x80"),
    ("miss_hint", "mh10", "alpha\nbeta\n", "!!!\n???", "y"),
    ("miss_hint", "mh11", "alpha\nbeta\ngamma\ndelta\n",
     "alpha\nzzz\nyyy\nwww", "y"),
    ("codepoints", "cp5", b"\xf0\x9f\x98"),
    ("align", "al7", ["a", "x", "b", "y", "c"], ["a", "b", "c"]),
    ("region", "re10", "a\r\nb\nc\r\nd\n", "a\nB\nc\nD\nextra\n", "\n"),
]

# ----------------------------------------------------------------
# Host scenarios. setup entries: (relpath, kind, data) with kind
# dir/file/link/fifo; data is content for file, target for link.
# ----------------------------------------------------------------
def S(label, op, setup, **kw):
    d = {"label": label, "op": op, "setup": setup}
    d.update(kw)
    return d


WORK = [("work", "dir", None)]
SCENARIOS = [
    S("E01", "edit", WORK + [("work/f.txt", "file", "hello world\nsecond\n")],
      path="f.txt", old="world", new="there"),
    S("E02", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="x"),
    S("E03", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="", new="y"),
    S("E04", "edit", WORK + [("work/f.txt", "file", "alpha\nbeta\n")],
      path="f.txt", old="gamma", new="delta"),
    S("E05", "edit", WORK + [("work/f.txt", "file", "alpha\nbeta\ngamma\n")],
      path="f.txt", old="beta\ndelta", new="x", allows_read=True),
    S("E06", "edit", WORK + [("work/f.txt", "file",
      "the quick brown fox jumps over\nsecond\n")],
      path="f.txt", old="zzz", new="the quick brown fox jumps over",
      allows_read=True),
    S("E07", "edit", WORK + [("work/f.txt", "file", "dup\ndup\ndup\n")],
      path="f.txt", old="dup", new="D"),
    S("E08", "edit", WORK + [("work/f.txt", "file", "dup\ndup\ndup\n")],
      path="f.txt", old="dup", new="D", replace_all=True),
    S("E09", "edit", WORK + [("work/f.txt", "file",
      "say " + LQ + "hi" + RQ + " ok\n")],
      path="f.txt", old="'hi'", new="'bye'"),
    S("E10", "edit", WORK + [("work/f.txt", "file", "one  \ntwo\t\nthree\n")],
      path="f.txt", old="one\ntwo", new="1\n2"),
    S("E11", "edit", WORK + [("work/f.txt", "file", "a\r\nb\r\nc\r\n")],
      path="f.txt", old="b", new="B\nB2"),
    S("E12", "edit", WORK + [("work/f.txt", "file", "a\r\nb\nc\r\nd\n")],
      path="f.txt", old="b\nc", new="B\nC"),
    S("E13", "edit", WORK + [("work/f.txt", "file", "a\r\nb\r\n")],
      path="f.txt", old="a\r\nb", new="a\nb"),
    S("E14", "edit", WORK + [("work/f.txt", "file", "a\nb\n")],
      path="f.txt", old="a\r\nb", new="a\nb"),
    S("E15", "edit", WORK + [("work/f.txt", "file", "one  \ntwo\n")],
      path="f.txt", old="one\ntwo", new="one  \ntwo"),
    S("E16", "edit", WORK, path="missing.txt", old="x", new="y"),
    S("E17", "edit", WORK + [("work/sub", "dir", None)],
      path="sub", old="x", new="y"),
    S("E18", "edit", WORK + [("work/f.txt", "file", b"a\xffb\n")],
      path="f.txt", old="a", new="b"),
    S("E19", "edit", WORK + [("work/f.txt", "file", BOM + b"hello\n")],
      path="f.txt", old="hello", new="bye"),
    S("E20", "edit", WORK + [("work/f.txt", "file", "hello\n")],
      path="f.txt", old="hello", new=BOM + b"bye"),
    S("E21", "edit", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "out\n")],
      path="../outside/f.txt", old="out", new="in"),
    S("E22", "edit", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "out\n")],
      path="../outside/f.txt", old="out", new="in", decisions=[False]),
    S("E23", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", decisions=[False]),
    S("E24", "edit", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "out\n")],
      path="../outside/f.txt", old="out", new="in",
      decisions=[True, False]),
    S("E25", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", format_mode=2,
      format_content="formatted\n"),
    S("E26", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", format_mode=3,
      format_content="formatted\n"),
    S("E27", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", format_mode=4),
    S("E28", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", format_mode=5),
    S("E29", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", format_mode=2,
      format_content=BOM + b"formatted\n"),
    S("E30", "edit", WORK + [("work/f.txt", "file", BOM + b"x\n")],
      path="f.txt", old="x", new="y", format_mode=2,
      format_content="formatted\n"),
    S("E31", "edit", WORK + [("work/real.txt", "file", "real\n"),
      ("work/link.txt", "link", "real.txt")],
      path="link.txt", old="real", new="edited"),
    S("E32", "edit", WORK + [("outside", "dir", None),
      ("outside/real.txt", "file", "real\n"),
      ("work/link.txt", "link", "../outside/real.txt")],
      path="link.txt", old="real", new="edited"),
    S("E33", "edit", WORK + [("work/link.txt", "link", "../outside/gone.txt")],
      path="link.txt", old="x", new="y"),
    S("E34", "edit", WORK + [("work/loop.txt", "link", "loop.txt")],
      path="loop.txt", old="x", new="y"),
    S("E35", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt/sub", old="x", new="y"),
    S("E36", "edit", WORK, path="a/b/c.txt", old="x", new="y"),
    S("E37", "edit", WORK + [("work/f.txt", "file",
      "a" + NBSP + "b\r\nc" + NBSP + "d\r\n")],
      path="f.txt", old=" b", new=" B", replace_all=True),
    S("E38", "edit", WORK + [("work/f.txt", "file", "a\nb\nc\n")],
      path="f.txt", old="a\r\nb", new="x\r\ny"),
    S("E39", "edit", WORK + [("work/f.txt", "file", "keep drop keep\n")],
      path="f.txt", old=" drop", new=""),
    S("E40", "edit", WORK + [("work/f.txt", "file", "all\n")],
      path="f.txt", old="all\n", new=""),
    S("E41", "edit", [("work", "dir", None), ("work/.git", "dir", None),
      ("work/sub", "dir", None), ("work/f.txt", "file", "top\n")],
      cwd="work/sub", path="../f.txt", old="top", new="TOP"),
    S("E42", "edit", WORK + [("home", "dir", None),
      ("home/f.txt", "file", "home\n")],
      path="~/f.txt", old="home", new="HOME"),
    S("E43", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="./sub/../f.txt", old="x", new="y"),
    S("E44", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path=ROOT + "/work/f.txt", old="x", new="y"),
    S("E45", "edit", WORK + [("work/pipe", "fifo", None)],
      path="pipe", old="x", new="y"),
    S("E46", "edit", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "out\n"),
      ("work/ldir", "link", "../outside")],
      path="ldir/f.txt", old="out", new="in"),
    S("E47", "edit", WORK + [("work/f.txt", "file",
      "\n".join("line%d" % i for i in range(20)) + "\n")],
      path="f.txt", old="line3\nline4X\nline5", new="y", allows_read=True),
    S("E48", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", locked=True),
    S("E49", "edit", WORK + [("work/f.txt", "file", "aaa\n")],
      path="f.txt", old="aa", new="b"),
    S("E50", "edit", WORK + [("work/f.txt", "file", "")],
      path="f.txt", old="x", new="y"),
    S("E51", "edit", WORK + [("work/f.txt", "file", BOM)],
      path="f.txt", old="x", new="y"),
    S("E52", "edit", WORK + [("work/f.txt", "file", "a" + EMDASH + "b\n")],
      path="f.txt", old="a-b", new="a--b"),
    S("E53", "edit", WORK + [("work/f.txt", "file", "one\r\ntwo\r\n")],
      path="f.txt", old="one\ntwo\n", new="1\n2\n"),
    S("E54", "edit", WORK, path="", old="x", new="y"),
    S("E55", "edit", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt", old="x", new="y", format_mode=1),
    # write
    S("W01", "write", WORK, path="new.txt", content="created\n"),
    S("W02", "write", WORK, path="a/b/c/new.txt", content="deep\n"),
    S("W03", "write", WORK + [("work/f.txt", "file", "old\nline2\n")],
      path="f.txt", content="new\nline2\n"),
    S("W04", "write", WORK + [("work/f.txt", "file", "same\n")],
      path="f.txt", content="same\n"),
    S("W05", "write", WORK, path="empty.txt", content=""),
    S("W06", "write", WORK + [("work/f.txt", "file", "data\n")],
      path="f.txt", content=""),
    S("W07", "write", WORK, path="bom.txt", content=BOM + b"text\n"),
    S("W08", "write", WORK + [("work/f.txt", "file", BOM + b"old\n")],
      path="f.txt", content="new\n"),
    S("W09", "write", WORK + [("work/f.txt", "file", "old\n")],
      path="f.txt", content=BOM + b"new\n"),
    S("W10", "write", WORK + [("outside", "dir", None)],
      path="../outside/new.txt", content="out\n"),
    S("W11", "write", WORK + [("outside", "dir", None)],
      path="../outside/new.txt", content="out\n", decisions=[False]),
    S("W12", "write", WORK, path="new.txt", content="x\n",
      decisions=[False]),
    S("W13", "write", WORK + [("work/sub", "dir", None)],
      path="sub", content="x\n"),
    S("W14", "write", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt/sub.txt", content="y\n"),
    S("W15", "write", WORK + [("outside", "dir", None),
      ("work/link.txt", "link", "../outside/target.txt")],
      path="link.txt", content="through\n"),
    S("W16", "write", WORK + [("work/link.txt", "link", "../nodir/target.txt")],
      path="link.txt", content="through\n"),
    S("W17", "write", WORK + [("work/real.txt", "file", "old\n"),
      ("work/link.txt", "link", "real.txt")],
      path="link.txt", content="new\n"),
    S("W18", "write", WORK + [("work/pipe", "fifo", None)],
      path="pipe", content="x\n"),
    S("W19", "write", WORK, path="new.txt", content="x\n", format_mode=2,
      format_content="formatted\n"),
    S("W20", "write", WORK, path="new.txt", content="x\n", format_mode=3,
      format_content="formatted\n"),
    S("W21", "write", WORK, path="new.txt", content="x\n", format_mode=4),
    S("W22", "write", WORK + [("work/f.txt", "file", b"a\xffb\n")],
      path="f.txt", content="clean\n"),
    S("W23", "write", WORK + [("work/f.txt", "file", BOM + b"a\xffb\n")],
      path="f.txt", content="clean\n"),
    S("W24", "write", WORK + [("outside", "dir", None),
      ("work/ldir", "link", "../outside")],
      path="ldir/new.txt", content="out\n"),
    S("W25", "write", WORK, path="sub/../new.txt", content="x\n"),
    S("W26", "write", WORK, path=".", content="x\n"),
    S("W27", "write", WORK, path="new.txt", content="x\n", locked=True),
    S("W28", "write", WORK, path="crlf.txt", content="a\r\nb\r\n"),
    S("W29", "write", WORK + [("work/f.txt", "file", BOM + b"same\n")],
      path="f.txt", content="same\n"),
    S("W30", "write", WORK + [("work/loop.txt", "link", "loop.txt")],
      path="loop.txt", content="x\n"),
    # resolve / permission
    S("P01", "perm", WORK + [("work/f.txt", "file", "x\n")], path="f.txt"),
    S("P02", "perm", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "x\n")], path="../outside/f.txt"),
    S("P03", "perm", [("work", "dir", None), (".git", "dir", None),
      ("outside", "dir", None), ("outside/f.txt", "file", "x\n")],
      path="../outside/f.txt"),
    S("P04", "perm", [("work", "dir", None), ("work/.git", "dir", None),
      ("work/sub", "dir", None), ("work/f.txt", "file", "x\n")],
      cwd="work/sub", path="../f.txt"),
    S("P05", "perm", WORK + [("proj", "dir", None),
      ("proj/f.txt", "file", "x\n")],
      path="../proj/f.txt", project=ROOT + "/proj"),
    S("P06", "perm", WORK + [("home", "dir", None),
      ("home/f.txt", "file", "x\n")],
      path="~/f.txt", home=ROOT + "/home"),
    S("P07", "perm", WORK + [("home", "dir", None),
      ("home/f.txt", "file", "x\n")], path="~/f.txt"),
    S("P08", "perm", WORK + [("home", "dir", None)], path="~"),
    S("P09", "perm", WORK, path=""),
    S("P10", "perm", WORK, path="/tmp/te_objdiff_elsewhere/f.txt"),
    S("P11", "perm", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "x\n")],
      path="../outside/f.txt",
      metadata=[("filepath", "/x"), ("parentDir", "/")]),
    S("P12", "perm", WORK + [("work/real.txt", "file", "x\n"),
      ("work/link.txt", "link", "real.txt")], path="link.txt"),
    S("P13", "perm", WORK + [("outside", "dir", None),
      ("outside/real.txt", "file", "x\n"),
      ("work/link.txt", "link", "../outside/real.txt")], path="link.txt"),
    S("P14", "perm", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "x\n"),
      ("work/ldir", "link", "../outside")], path="ldir/f.txt"),
    S("P15", "perm", WORK, path="missing/deep.txt"),
    S("P16", "perm", [("work", "dir", None), ("work/.hg", "dir", None),
      ("work/sub", "dir", None), ("work/f.txt", "file", "x\n")],
      cwd="work/sub", path="../f.txt"),
    # direct host/commit surface
    S("C01", "commit_text", WORK, path="new.txt", content="created\n"),
    S("C02", "commit_text", WORK + [("work/f.txt", "file", BOM + b"old\n")],
      path="f.txt", content="new\n"),
    S("C03", "commit_text", WORK + [("work/sub", "dir", None)],
      path="sub", content="x\n"),
    S("C04", "commit_formatted", WORK, path="new.txt", content="x\n",
      format_mode=2, format_content="formatted\n"),
    S("C05", "read_whole", WORK + [("work/f.txt", "file", "data\n")],
      path="f.txt"),
    S("C06", "read_whole", WORK, path="missing.txt"),
    S("C07", "read_whole", WORK + [("work/sub", "dir", None)], path="sub"),
    S("C08", "read_whole", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt/sub"),
    S("C09", "read_whole", WORK + [("work/loop.txt", "link", "loop.txt")],
      path="loop.txt"),
    S("C10", "write_whole", WORK, path="a/b/new.txt", content="deep\n"),
    S("C11", "write_whole", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt/sub.txt", content="y\n"),
    S("C12", "write_whole", WORK + [("work/sub", "dir", None)],
      path="sub", content="x\n"),
    S("C13", "write_whole", WORK + [("outside", "dir", None),
      ("work/link.txt", "link", "../outside/target.txt")],
      path="link.txt", content="through\n"),
    S("C14", "mkdir_p", WORK, path="a/b/c"),
    S("C15", "mkdir_p", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt"),
    S("C16", "mkdir_p", WORK + [("work/f.txt", "file", "x\n")],
      path="f.txt/sub"),
    S("C17", "mkdir_p", WORK + [("work/link", "link", "../gone")],
      path="link"),
    S("C18", "mkdir_p", WORK, path="/"),
    S("C19", "mkdir_p", WORK, path="."),
    S("C20", "mkdir_p", WORK, path=""),
]


# ----------------------------------------------------------------
# Emitters
# ----------------------------------------------------------------
ML_PROLOGUE = r'''
(* Differential oracle for tool_edit: runs the real
   lib/tool_edit.ml (copies in oracle_src/) against a real temp
   tree at /tmp/te_objdiff_root and prints one block per case;
   the SLA harness mirrors it over an injected host table.
   Generated by gen_tool_edit_diff.py from a shared case table. *)
module T = Tool_edit

let root = "/tmp/te_objdiff_root"

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s %s\n" label (esc value)
let line_int label value = Printf.printf "%s %d\n" label value
let line_bool label value =
  Printf.printf "%s %s\n" label (if value then "true" else "false")

let show_diff label (d : T.file_diff) =
  line (label ^ ".file") d.file;
  line (label ^ ".patch") d.patch;
  line_int (label ^ ".add") d.additions;
  line_int (label ^ ".del") d.deletions;
  line (label ^ ".status") (T.status_to_string d.status)

let show_request label (r : T.permission_request) =
  line (label ^ ".action") r.action;
  line (label ^ ".resources") (String.concat ";" r.resources);
  line (label ^ ".save") (String.concat ";" r.save);
  (match r.files with
   | None -> line (label ^ ".files") "none"
   | Some files ->
       line_int (label ^ ".files") (List.length files);
       List.iteri
         (fun i d -> show_diff (Printf.sprintf "%s.files%d" label i) d)
         files);
  match r.metadata with
  | None -> line (label ^ ".metadata") "none"
  | Some pairs ->
      line (label ^ ".metadata")
        (String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) pairs))

let show_requests label requests =
  line_int (label ^ ".count") (List.length requests);
  List.iteri
    (fun i r -> show_request (Printf.sprintf "%s.%d" label i) r)
    requests

let show_matches label matches =
  line_int (label ^ ".count") (List.length matches);
  List.iteri
    (fun i (m : T.match_) ->
      Printf.printf "%s.%d %d %d\n" label i m.start m.end_)
    matches

let rec rm_rf path =
  match Unix.lstat path with
  | exception Unix.Unix_error _ -> ()
  | stat -> (
      match stat.Unix.st_kind with
      | Unix.S_DIR ->
          Array.iter
            (fun name -> rm_rf (path ^ "/" ^ name))
            (Sys.readdir path);
          Unix.rmdir path
      | _ -> Unix.unlink path)

let decisions = ref []
let auth_log = ref []
let format_mode = ref 0
let format_content = ref ""
let format_log = ref []

let reset () =
  rm_rf root;
  Unix.mkdir root 0o755;
  decisions := [];
  auth_log := [];
  format_mode := 0;
  format_content := "";
  format_log := []

let authorize request =
  auth_log := !auth_log @ [ request ];
  match !decisions with
  | [] -> true
  | d :: rest ->
      decisions := rest;
      d

let format_file path =
  format_log := !format_log @ [ path ];
  match !format_mode with
  | 0 -> false
  | 1 -> true
  | 2 ->
      T.write_whole path !format_content;
      true
  | 3 ->
      T.write_whole path !format_content;
      false
  | 4 ->
      Unix.unlink path;
      true
  | _ ->
      Unix.unlink path;
      false

let setup_dir rel = T.mkdir_p (root ^ "/" ^ rel)

let setup_file rel content =
  T.mkdir_p (Tool_read.dirname (root ^ "/" ^ rel));
  let oc = open_out_bin (root ^ "/" ^ rel) in
  output_string oc content;
  close_out oc

let setup_link rel target =
  T.mkdir_p (Tool_read.dirname (root ^ "/" ^ rel));
  Unix.symlink target (root ^ "/" ^ rel)

let setup_fifo rel =
  T.mkdir_p (Tool_read.dirname (root ^ "/" ^ rel));
  Unix.mkfifo (root ^ "/" ^ rel) 0o644

let snapshot label =
  let acc = ref [] in
  let rec walk rel =
    let path = if rel = "" then root else root ^ "/" ^ rel in
    Array.iter
      (fun name ->
        let child = if rel = "" then name else rel ^ "/" ^ name in
        let cpath = root ^ "/" ^ child in
        match (Unix.lstat cpath).Unix.st_kind with
        | Unix.S_DIR ->
            acc := (child, "dir", "") :: !acc;
            walk child
        | Unix.S_REG -> acc := (child, "file", T.read_whole cpath) :: !acc
        | Unix.S_LNK -> acc := (child, "link", Unix.readlink cpath) :: !acc
        | _ -> acc := (child, "other", "") :: !acc)
      (Sys.readdir path)
  in
  walk "";
  let entries =
    List.sort (fun (a, _, _) (b, _, _) -> String.compare a b) !acc
  in
  line_int (label ^ ".snap.count") (List.length entries);
  List.iter
    (fun (rel, kind, data) ->
      Printf.printf "%s.snap %s %s %s\n" label rel kind (esc data))
    entries

let show_logs label =
  show_requests (label ^ ".auth") !auth_log;
  line_int (label ^ ".fmt.count") (List.length !format_log);
  List.iteri
    (fun i path -> line (Printf.sprintf "%s.fmt.%d" label i) path)
    !format_log

let () = Unix.putenv "HOME" (root ^ "/home")
'''

SLA_PROLOGUE = r'''
// Differential harness for tool_edit: mirrors
// oracle_tool_edit.ml case for case over an injected TeHost
// table rooted at /tmp/te_objdiff_root. Generated by
// gen_tool_edit_diff.py from a shared case table.
@import "../src/tool_edit.sla";

fn h_root() -> Str { return te_s("/tmp/te_objdiff_root"); }

fn h_hex_val(c: i64) -> i64 {
    if c >= 48 && c <= 57 { return c - 48; };
    return c - 87;
}

fn h_b(hex: string) -> Str {
    let s: Str = te_s(hex);
    let out: Vec<u8> = Vec::new();
    let i: i64 = 0;
    while i + 1 < te_len(s) {
        out.push((h_hex_val(te_byte(s, i)) * 16
            + h_hex_val(te_byte(s, i + 1))) as u8);
        i = i + 2;
    }
    return str_from_vec(out);
}

fn h_esc(s: Str) -> Str {
    let pieces: Vec<Str> = Vec::new();
    let i: i64 = 0;
    let run_start: i64 = 0;
    while i < te_len(s) {
        let c: i64 = te_byte(s, i);
        if c == 92 || c == 10 || c == 13 || c == 9 || c < 32 || c > 126 {
            if i > run_start {
                pieces.push(te_sub(s, run_start, i - run_start));
            };
            if c == 92 { pieces.push(te_s("\\\\")); }
            else if c == 10 { pieces.push(te_s("\\n")); }
            else if c == 13 { pieces.push(te_s("\\r")); }
            else if c == 9 { pieces.push(te_s("\\t")); }
            else {
                pieces.push(te_s("\\x"));
                pieces.push(te_byte_str(h_hex_digit(c / 16)));
                pieces.push(te_byte_str(h_hex_digit(c % 16)));
            };
            run_start = i + 1;
        };
        i = i + 1;
    }
    if te_len(s) > run_start {
        pieces.push(te_sub(s, run_start, te_len(s) - run_start));
    };
    return te_pieces_join(&pieces);
}

fn h_hex_digit(v: i64) -> i64 {
    if v < 10 { return 48 + v; };
    return 87 + v;
}

fn h_line(label: Str, value: Str) {
    let out: Str = str_cat(label, te_s(" "));
    out = str_cat(out, h_esc(value));
    str_println(out);
}

fn h_line_int(label: Str, value: i64) {
    h_line(label, te_int_str(value));
}

fn h_line_bool(label: Str, value: bool) {
    if value { h_line(label, te_s("true")); }
    else { h_line(label, te_s("false")); };
}

fn h_cat(label: Str, suffix: string) -> Str {
    return str_cat(label, te_s(suffix));
}

fn h_show_diff(label: Str, d: TeFileDiff) {
    h_line(h_cat(label, ".file"), d.file);
    h_line(h_cat(label, ".patch"), d.patch);
    h_line_int(h_cat(label, ".add"), d.additions);
    h_line_int(h_cat(label, ".del"), d.deletions);
    h_line(h_cat(label, ".status"), te_status_to_string(d.status));
}

fn h_join_list(parts: &Vec<Str>) -> Str {
    return te_join(parts, te_s(";"));
}

fn h_show_request(label: Str, r: TePermRequest) {
    h_line(h_cat(label, ".action"), r.action);
    h_line(h_cat(label, ".resources"), h_join_list(&r.resources));
    h_line(h_cat(label, ".save"), h_join_list(&r.save));
    if r.has_files {
        h_line_int(h_cat(label, ".files"), len(r.files));
        let i: i64 = 0;
        while i < len(r.files) {
            h_show_diff(str_cat(h_cat(label, ".files"), te_int_str(i)),
                        r.files[i]);
            i = i + 1;
        }
    } else {
        h_line(h_cat(label, ".files"), te_s("none"));
    };
    if r.has_metadata {
        let out: Str = te_s("");
        let j: i64 = 0;
        while j < len(r.metadata) {
            if j > 0 { out = str_cat(out, te_s(";")); };
            out = str_cat(out, r.metadata[j].key);
            out = str_cat(out, te_s("="));
            out = str_cat(out, r.metadata[j].value);
            j = j + 1;
        }
        h_line(h_cat(label, ".metadata"), out);
    } else {
        h_line(h_cat(label, ".metadata"), te_s("none"));
    };
}

fn h_show_requests(label: Str, requests: &Vec<TePermRequest>) {
    h_line_int(h_cat(label, ".count"), len(requests));
    let i: i64 = 0;
    while i < len(requests) {
        h_show_request(str_cat(h_cat(label, "."), te_int_str(i)),
                       requests[i]);
        i = i + 1;
    }
}

fn h_show_matches(label: Str, matches: &Vec<TeMatch>) {
    h_line_int(h_cat(label, ".count"), len(matches));
    let i: i64 = 0;
    while i < len(matches) {
        let out: Str = str_cat(h_cat(label, "."), te_int_str(i));
        out = str_cat(out, te_s(" "));
        out = str_cat(out, te_int_str(matches[i].start));
        out = str_cat(out, te_s(" "));
        out = str_cat(out, te_int_str(matches[i].end_));
        str_println(out);
        i = i + 1;
    }
}

fn h_host_new() -> TeHost {
    let entries: Vec<TeEntry> = Vec::new();
    entries.push(TeEntry { path: te_s("/"), kind: 2,
        content: str_empty(), target: str_empty(),
        has_real: true, real: te_s("/") });
    entries.push(TeEntry { path: te_s("/tmp"), kind: 2,
        content: str_empty(), target: str_empty(),
        has_real: true, real: te_s("/tmp") });
    entries.push(TeEntry { path: h_root(), kind: 2,
        content: str_empty(), target: str_empty(),
        has_real: true, real: h_root() });
    return TeHost {
        entries: entries,
        has_home_env: true,
        home_env: str_cat(h_root(), te_s("/home")),
        decisions: Vec::new(),
        decision_pos: 0,
        auth_log: Vec::new(),
        format_mode: 0,
        format_content: str_empty(),
        format_log: Vec::new(),
        locks: Vec::new(),
    };
}

fn h_add(host: &TeHost, path: Str, kind: i64, content: Str,
         target: Str, has_real: bool, real: Str) {
    host.entries.push(TeEntry {
        path: path, kind: kind, content: content, target: target,
        has_real: has_real, real: real,
    });
}

fn h_str_cmp(a: Str, b: Str) -> i64 {
    let n: i64 = te_len(a);
    if te_len(b) < n { n = te_len(b); };
    let i: i64 = 0;
    while i < n {
        if te_byte(a, i) != te_byte(b, i) {
            return te_byte(a, i) - te_byte(b, i);
        };
        i = i + 1;
    }
    return te_len(a) - te_len(b);
}

fn h_snapshot(label: Str, host: &TeHost) {
    let prefix: Str = str_cat(h_root(), te_s("/"));
    let idxs: Vec<i64> = Vec::new();
    let i: i64 = 0;
    while i < len(host.entries) {
        let entry_path: Str = host.entries[i].path;
        if host.entries[i].kind != 0 && te_starts_with(entry_path, prefix) {
            // skip spellings under a symlink ancestor
            let rel: Str = te_sub(entry_path, te_len(prefix),
                                  te_len(entry_path) - te_len(prefix));
            let parts: Vec<Str> = te_split_char(rel, 47);
            let under_link: bool = false;
            let acc: Str = h_root();
            let p: i64 = 0;
            while p + 1 < len(parts) && !under_link {
                acc = str_cat(str_cat(acc, te_s("/")), parts[p]);
                let aidx: i64 = te_host_find(host, acc);
                if aidx >= 0 && host.entries[aidx].kind == 3 {
                    under_link = true;
                };
                p = p + 1;
            }
            if !under_link { idxs.push(i); };
        };
        i = i + 1;
    }
    let a: i64 = 1;
    while a < len(idxs) {
        let cur: i64 = idxs[a];
        let bidx: i64 = a - 1;
        while bidx >= 0
            && h_str_cmp(host.entries[idxs[bidx]].path,
                         host.entries[cur].path) > 0 {
            idxs[bidx + 1] = idxs[bidx];
            bidx = bidx - 1;
        }
        idxs[bidx + 1] = cur;
        a = a + 1;
    }
    h_line_int(h_cat(label, ".snap.count"), len(idxs));
    let k: i64 = 0;
    while k < len(idxs) {
        let entry: TeEntry = host.entries[idxs[k]];
        let rel2: Str = te_sub(entry.path, te_len(prefix),
                               te_len(entry.path) - te_len(prefix));
        let kind_name: Str = te_s("other");
        let data: Str = str_empty();
        if entry.kind == 2 { kind_name = te_s("dir"); }
        else if entry.kind == 1 { kind_name = te_s("file"); data = entry.content; }
        else if entry.kind == 3 { kind_name = te_s("link"); data = entry.target; };
        let out: Str = h_cat(label, ".snap ");
        out = str_cat(out, rel2);
        out = str_cat(out, te_s(" "));
        out = str_cat(out, kind_name);
        out = str_cat(out, te_s(" "));
        out = str_cat(out, h_esc(data));
        str_println(out);
        k = k + 1;
    }
}

fn h_show_logs(label: Str, host: &TeHost) {
    h_show_requests(h_cat(label, ".auth"), &host.auth_log);
    h_line_int(h_cat(label, ".fmt.count"), len(host.format_log));
    let i: i64 = 0;
    while i < len(host.format_log) {
        h_line(str_cat(h_cat(label, ".fmt."), te_int_str(i)),
               host.format_log[i]);
        i = i + 1;
    }
}
'''


STATUS_ML = {"added": "T.Added", "deleted": "T.Deleted",
             "modified": "T.Modified"}
STATUS_SLA = {"added": "TeStatus::Added", "deleted": "TeStatus::Deleted",
              "modified": "TeStatus::Modified"}


def pure_ml(case):
    kind, label, args = case[0], case[1], case[2:]
    a = [ml_str(x) if isinstance(x, (str, bytes)) else x for x in args]
    L = ml_str(label)
    if kind == "ident":
        return [
            f'line {L} (T.Edit.name ^ "|" ^ T.Edit.id ^ "|" ^ '
            f'T.Edit.permission_action);',
            f'line_bool {L} T.Edit.codemode;',
            f'line {L} T.Edit.codemode_description;',
            f'line {L} T.Edit.description;',
            f'line {L} (T.Write.name ^ "|" ^ T.Write.id ^ "|" ^ '
            f'T.Write.permission_action);',
            f'line_bool {L} T.Write.codemode;',
            f'line {L} T.Write.codemode_description;',
            f'line {L} T.Write.description;',
            f'line {L} (T.Patch.name ^ "|" ^ T.Patch.id ^ "|" ^ '
            f'T.Patch.permission_action);',
            f'line_bool {L} T.Patch.codemode;',
            f'line {L} T.Patch.codemode_description;',
            f'line {L} (T.status_to_string T.Added);',
            f'line {L} (T.status_to_string T.Deleted);',
            f'line {L} (T.status_to_string T.Modified);',
            f'line_int {L} T.hint_lines;',
            f'line_int {L} T.hint_line_length;',
            f'line {L} T.bom_bytes;',
        ]
    if kind == "starts_with":
        return [f'line_bool {L} (T.starts_with {a[0]} {a[1]});']
    if kind == "replace_all":
        return [f'line {L} (T.replace_all {a[0]} ~from:{a[1]} ~to_:{a[2]});']
    if kind == "count":
        return [f'line_int {L} (T.count_occurrences {a[0]} {a[1]});']
    if kind == "trim_end":
        return [f'line {L} (T.trim_end {a[0]});']
    if kind == "trim":
        return [f'line {L} (T.trim {a[0]});']
    if kind == "valid_utf8":
        return [f'line_bool {L} (T.is_valid_utf8 {a[0]});']
    if kind == "codepoints":
        return [f'line {L} (String.concat ";" (List.map '
                f'(fun (cp, off, len) -> Printf.sprintf "%d:%d:%d" cp off len) '
                f'(T.codepoints {a[0]})));']
    if kind == "bom_split":
        return [f'let (bom, text) = T.split_bom {a[0]} in '
                f'line_bool {L} bom; line {L} text;']
    if kind == "bom_join":
        return [f'line {L} (T.join_bom {a[0]} {ml_bool(args[1])});']
    if kind == "normalize_cp":
        return [f'line {L} (match T.normalize_codepoint {args[0]} with '
                f'Some c -> String.make 1 c | None -> "none");']
    if kind == "normalize":
        return [f'line {L} (T.normalize_for_match {a[0]});']
    if kind == "find_occ":
        return [f'show_matches {L} (T.find_occurrences {a[0]} {a[1]});']
    if kind == "find_uni":
        return [f'show_matches {L} (T.find_unicode_occurrences {a[0]} {a[1]});']
    if kind == "find_line":
        return [f'show_matches {L} (T.find_line_occurrences {a[0]} {a[1]});']
    if kind == "bare_lf":
        return [f'line_bool {L} (T.has_bare_lf {a[0]});']
    if kind == "line_ending":
        return [f'line {L} (T.line_ending {a[0]} {a[1]});']
    if kind == "align":
        before = "[" + "; ".join(ml_str(x) for x in args[0]) + "]"
        after = "[" + "; ".join(ml_str(x) for x in args[1]) + "]"
        return [f'line {L} (String.concat ";" (Array.to_list '
                f'(Array.map (function Some i -> string_of_int i | None -> "-") '
                f'(T.align_lines {before} {after}))));']
    if kind == "region":
        return [f'line {L} (T.with_region_endings {a[0]} {a[1]} {a[2]});']
    if kind == "match_view":
        return [
            f'let (matches, replace) = T.match_view {a[0]} {a[1]} {a[2]} in',
            f'show_matches {L} matches;',
            f'List.iteri (fun i m -> line '
            f'(Printf.sprintf "%s.repl%d" {L} i) (replace m)) matches;',
        ]
    if kind == "miss_hint":
        return [f'line {L} (match T.miss_hint {a[0]} {a[1]} {a[2]} with '
                f'Some hint -> hint | None -> "none");']
    if kind == "diff_lines":
        return [f'line {L} (String.concat "|" '
                f'(List.map esc (T.diff_lines {a[0]})));']
    if kind == "diff_ops":
        before = "[" + "; ".join(ml_str(x) for x in args[0]) + "]"
        after = "[" + "; ".join(ml_str(x) for x in args[1]) + "]"
        return [f'line {L} (String.concat ";" (List.map '
                f'(function T.Keep s -> "K" ^ esc s | T.Add s -> "A" ^ esc s '
                f'| T.Remove s -> "R" ^ esc s) '
                f'(T.diff_ops {before} {after})));']
    if kind == "diff_ops_text":
        return [f'line {L} (String.concat ";" (List.map '
                f'(function T.Keep s -> "K" ^ esc s | T.Add s -> "A" ^ esc s '
                f'| T.Remove s -> "R" ^ esc s) '
                f'(T.diff_ops (T.diff_lines {a[0]}) (T.diff_lines {a[1]}))));']
    if kind == "slices":
        return [f'line {L} (String.concat ";" (Array.to_list '
                f'(Array.map (fun (s : T.line_slice) -> '
                f'Printf.sprintf "%d:%d:%d" s.off s.len s.hash) '
                f'(T.slice_lines {a[0]}))));']
    if kind == "slice_eq":
        return [f'line_bool {L} (T.slice_equal {a[0]} {a[1]} '
                f'(T.slice_lines {a[0]}).({args[2]}) '
                f'(T.slice_lines {a[1]}).({args[3]}));']
    if kind == "patch_header":
        return [f'line {L} (T.patch_header {a[0]});']
    if kind == "range_text":
        return [f'line {L} (T.range_text {args[0]} {args[1]});']
    if kind == "structured":
        return [f'let (patch, additions, deletions) = '
                f'T.structured_patch {a[0]} {a[1]} {a[2]} in '
                f'line {L} patch; line_int {L} additions; '
                f'line_int {L} deletions;']
    if kind == "whole":
        return [f'show_diff {L} (T.whole_diff {a[0]} {a[1]} {a[2]} '
                f'{STATUS_ML[args[3]]});']
    if kind == "file_diff":
        return [f'show_diff {L} (T.file_diff ~status:{STATUS_ML[args[0]]} '
                f'{a[1]} {a[2]} {a[3]});']
    if kind == "denied":
        return [f'line {L} (match T.denied '
                f'{{ T.action = {a[0]}; resources = []; save = []; '
                f'files = None; metadata = None }} with '
                f'Error message -> message | Ok _ -> "ok");']
    if kind == "utf8_lossy":
        return [f'line {L} (Tool_read.utf8_lossy {a[0]});']
    if kind == "dirname":
        return [f'line {L} (Tool_read.dirname {a[0]});']
    raise ValueError(kind)


def sla_vec_str(items, name):
    lines = [f'let {name}: Vec<Str> = Vec::new();']
    for x in items:
        lines.append(f'{name}.push({sla_str(x)});')
    return lines


def pure_sla(case, uid):
    kind, label, args = case[0], case[1], case[2:]
    a = [sla_str(x) if isinstance(x, (str, bytes)) else x for x in args]
    L = sla_str(label)
    v = "v%d" % uid
    if kind == "ident":
        return [
            f'h_line({L}, str_cat(str_cat(str_cat(str_cat(te_edit_name(), te_s("|")), te_edit_id()), te_s("|")), te_edit_permission_action()));',
            f'h_line_bool({L}, te_edit_codemode());',
            f'h_line({L}, te_edit_codemode_description());',
            f'h_line({L}, te_edit_description());',
            f'h_line({L}, str_cat(str_cat(str_cat(str_cat(te_write_name(), te_s("|")), te_write_id()), te_s("|")), te_write_permission_action()));',
            f'h_line_bool({L}, te_write_codemode());',
            f'h_line({L}, te_write_codemode_description());',
            f'h_line({L}, te_write_description());',
            f'h_line({L}, str_cat(str_cat(str_cat(str_cat(te_patch_name(), te_s("|")), te_patch_id()), te_s("|")), te_patch_permission_action()));',
            f'h_line_bool({L}, te_patch_codemode());',
            f'h_line({L}, te_patch_codemode_description());',
            f'h_line({L}, te_status_to_string(TeStatus::Added));',
            f'h_line({L}, te_status_to_string(TeStatus::Deleted));',
            f'h_line({L}, te_status_to_string(TeStatus::Modified));',
            f'h_line_int({L}, te_hint_lines());',
            f'h_line_int({L}, te_hint_line_length());',
            f'h_line({L}, te_bom_bytes());',
        ]
    if kind == "starts_with":
        return [f'h_line_bool({L}, te_starts_with({a[0]}, {a[1]}));']
    if kind == "replace_all":
        return [f'h_line({L}, te_replace_all({a[0]}, {a[1]}, {a[2]}));']
    if kind == "count":
        return [f'h_line_int({L}, te_count_occurrences({a[0]}, {a[1]}));']
    if kind == "trim_end":
        return [f'h_line({L}, te_trim_end({a[0]}));']
    if kind == "trim":
        return [f'h_line({L}, te_trim({a[0]}));']
    if kind == "valid_utf8":
        return [f'h_line_bool({L}, te_is_valid_utf8({a[0]}));']
    if kind == "codepoints":
        return [
            f'let {v}: Vec<TeCodepoint> = te_codepoints({a[0]});',
            f'let {v}out: Str = te_s("");',
            f'let {v}i: i64 = 0;',
            f'while {v}i < len({v}) {{',
            f'    if {v}i > 0 {{ {v}out = str_cat({v}out, te_s(";")); }};',
            f'    {v}out = str_cat({v}out, te_int_str({v}[{v}i].cp));',
            f'    {v}out = str_cat({v}out, te_s(":"));',
            f'    {v}out = str_cat({v}out, te_int_str({v}[{v}i].offset));',
            f'    {v}out = str_cat({v}out, te_s(":"));',
            f'    {v}out = str_cat({v}out, te_int_str({v}[{v}i].len));',
            f'    {v}i = {v}i + 1;',
            '}',
            f'h_line({L}, {v}out);',
        ]
    if kind == "bom_split":
        return [
            f'let {v}: TeBomSplit = te_split_bom({a[0]});',
            f'h_line_bool({L}, {v}.bom);',
            f'h_line({L}, {v}.text);',
        ]
    if kind == "bom_join":
        return [f'h_line({L}, te_join_bom({a[0]}, {sla_bool(args[1])}));']
    if kind == "normalize_cp":
        return [
            f'let {v}: i64 = te_normalize_codepoint({args[0]});',
            f'if {v} >= 0 {{ h_line({L}, te_byte_str({v})); }} '
            f'else {{ h_line({L}, te_s("none")); }};',
        ]
    if kind == "normalize":
        return [f'h_line({L}, te_normalize_for_match({a[0]}));']
    if kind == "find_occ":
        return [f'let {v}: Vec<TeMatch> = te_find_occurrences({a[0]}, {a[1]});',
                f'h_show_matches({L}, &{v});']
    if kind == "find_uni":
        return [f'let {v}: Vec<TeMatch> = te_find_unicode_occurrences({a[0]}, {a[1]});',
                f'h_show_matches({L}, &{v});']
    if kind == "find_line":
        return [f'let {v}: Vec<TeMatch> = te_find_line_occurrences({a[0]}, {a[1]});',
                f'h_show_matches({L}, &{v});']
    if kind == "bare_lf":
        return [f'h_line_bool({L}, te_has_bare_lf({a[0]}));']
    if kind == "line_ending":
        return [f'h_line({L}, te_line_ending({a[0]}, {a[1]}));']
    if kind == "align":
        lines = sla_vec_str(args[0], v + "b") + sla_vec_str(args[1], v + "a")
        lines += [
            f'let {v}: Vec<i64> = te_align_lines(&{v}b, &{v}a);',
            f'let {v}out: Str = te_s("");',
            f'let {v}i: i64 = 0;',
            f'while {v}i < len({v}) {{',
            f'    if {v}i > 0 {{ {v}out = str_cat({v}out, te_s(";")); }};',
            f'    if {v}[{v}i] < 0 {{ {v}out = str_cat({v}out, te_s("-")); }}',
            f'    else {{ {v}out = str_cat({v}out, te_int_str({v}[{v}i])); }};',
            f'    {v}i = {v}i + 1;',
            '}',
            f'h_line({L}, {v}out);',
        ]
        return lines
    if kind == "region":
        return [f'h_line({L}, te_with_region_endings({a[0]}, {a[1]}, {a[2]}));']
    if kind == "match_view":
        return [
            f'let {v}: TeMatchView = te_match_view({a[0]}, {a[1]}, {a[2]});',
            f'h_show_matches({L}, &{v}.matches);',
            f'let {v}i: i64 = 0;',
            f'while {v}i < len({v}.matches) {{',
            f'    h_line(str_cat(str_cat({L}, te_s(".repl")), te_int_str({v}i)),',
            f'           te_match_view_replace({v}, {v}.matches[{v}i]));',
            f'    {v}i = {v}i + 1;',
            '}',
        ]
    if kind == "miss_hint":
        return [
            f'match te_miss_hint({a[0]}, {a[1]}, {a[2]}) {{',
            f'    Some(hint) => {{ h_line({L}, hint); }},',
            f'    None => {{ h_line({L}, te_s("none")); }}',
            '}',
        ]
    if kind == "diff_lines":
        return [
            f'let {v}: Vec<Str> = te_diff_lines({a[0]});',
            f'let {v}out: Str = te_s("");',
            f'let {v}i: i64 = 0;',
            f'while {v}i < len({v}) {{',
            f'    if {v}i > 0 {{ {v}out = str_cat({v}out, te_s("|")); }};',
            f'    {v}out = str_cat({v}out, h_esc({v}[{v}i]));',
            f'    {v}i = {v}i + 1;',
            '}',
            f'h_line({L}, {v}out);',
        ]
    if kind in ("diff_ops", "diff_ops_text"):
        if kind == "diff_ops":
            lines = sla_vec_str(args[0], v + "b") + sla_vec_str(args[1], v + "a")
            lines.append(f'let {v}: Vec<TeDiffOp> = te_diff_ops(&{v}b, &{v}a);')
        else:
            lines = [f'let {v}b: Vec<Str> = te_diff_lines({a[0]});',
                     f'let {v}a: Vec<Str> = te_diff_lines({a[1]});',
                     f'let {v}: Vec<TeDiffOp> = te_diff_ops(&{v}b, &{v}a);']
        lines += [
            f'let {v}out: Str = te_s("");',
            f'let {v}i: i64 = 0;',
            f'while {v}i < len({v}) {{',
            f'    if {v}i > 0 {{ {v}out = str_cat({v}out, te_s(";")); }};',
            f'    if {v}[{v}i].kind == 0 {{ {v}out = str_cat({v}out, te_s("K")); }}',
            f'    else if {v}[{v}i].kind == 1 {{ {v}out = str_cat({v}out, te_s("A")); }}',
            f'    else {{ {v}out = str_cat({v}out, te_s("R")); }};',
            f'    {v}out = str_cat({v}out, h_esc({v}[{v}i].text));',
            f'    {v}i = {v}i + 1;',
            '}',
            f'h_line({L}, {v}out);',
        ]
        return lines
    if kind == "slices":
        return [
            f'let {v}: Vec<TeSlice> = te_slice_lines({a[0]});',
            f'let {v}out: Str = te_s("");',
            f'let {v}i: i64 = 0;',
            f'while {v}i < len({v}) {{',
            f'    if {v}i > 0 {{ {v}out = str_cat({v}out, te_s(";")); }};',
            f'    {v}out = str_cat({v}out, te_int_str({v}[{v}i].off));',
            f'    {v}out = str_cat({v}out, te_s(":"));',
            f'    {v}out = str_cat({v}out, te_int_str({v}[{v}i].len));',
            f'    {v}out = str_cat({v}out, te_s(":"));',
            f'    {v}out = str_cat({v}out, te_int_str({v}[{v}i].hash));',
            f'    {v}i = {v}i + 1;',
            '}',
            f'h_line({L}, {v}out);',
        ]
    if kind == "slice_eq":
        return [
            f'let {v}b: Vec<TeSlice> = te_slice_lines({a[0]});',
            f'let {v}a: Vec<TeSlice> = te_slice_lines({a[1]});',
            f'h_line_bool({L}, te_slice_equal({a[0]}, {a[1]}, '
            f'{v}b[{args[2]}], {v}a[{args[3]}]));',
        ]
    if kind == "patch_header":
        return [f'h_line({L}, te_patch_header({a[0]}));']
    if kind == "range_text":
        return [f'h_line({L}, te_range_text({args[0]}, {args[1]}));']
    if kind == "structured":
        return [
            f'let {v}: TePatchResult = te_structured_patch({a[0]}, {a[1]}, {a[2]});',
            f'h_line({L}, {v}.patch);',
            f'h_line_int({L}, {v}.additions);',
            f'h_line_int({L}, {v}.deletions);',
        ]
    if kind == "whole":
        return [f'h_show_diff({L}, te_whole_diff({a[0]}, {a[1]}, {a[2]}, '
                f'{STATUS_SLA[args[3]]}));']
    if kind == "file_diff":
        return [f'h_show_diff({L}, te_file_diff({STATUS_SLA[args[0]]}, '
                f'{a[1]}, {a[2]}, {a[3]}));']
    if kind == "denied":
        return [
            f'let {v}: TePermRequest = TePermRequest {{ action: {a[0]}, '
            f'resources: Vec::new(), save: Vec::new(), has_files: false, '
            f'files: Vec::new(), has_metadata: false, metadata: Vec::new() }};',
            f'h_line({L}, te_denied({v}));',
        ]
    if kind == "utf8_lossy":
        return [f'h_line({L}, te_utf8_lossy({a[0]}));']
    if kind == "dirname":
        return [f'h_line({L}, te_dirname({a[0]}));']
    raise ValueError(kind)



SCENARIOS += [
    S("E56", "edit", WORK + [("work/sub", "dir", None),
      ("work/link", "link", "sub")], path="link", old="x", new="y"),
    S("E57", "edit", WORK + [("work/f.txt", "file", "\r\n")],
      path="f.txt", old="\r\n", new="\n"),
    S("W31", "write", WORK + [("work/sub", "dir", None),
      ("work/link", "link", "sub")], path="link", content="x\n"),
    S("W32", "write", WORK, path="new.txt", content="x\n", format_mode=1),
    S("P17", "perm", WORK + [("outside", "dir", None),
      ("outside/f.txt", "file", "x\n")],
      path="../outside/f.txt", project="/"),
    S("P18", "perm", [("work", "dir", None), ("work/sub", "dir", None),
      ("work/f.txt", "file", "x\n")], cwd="work/sub/..", path="f.txt"),
    S("C22", "commit_text", WORK + [("work/sub", "dir", None),
      ("work/link", "link", "sub")], path="link", content="x\n"),
    S("C23", "commit_formatted", WORK, path="new.txt", content="x\n",
      format_mode=4),
    S("C24", "read_whole", WORK + [("work/link.txt", "link", "gone.txt")],
      path="link.txt"),
]

KIND_CODE = {"file": 1, "dir": 2, "link": 3, "fifo": 4}


def scenario_entries(scen):
    """Host table entries for the SLA side: setup + auto ancestor
    dirs, with realpath facts computed from the spec."""
    spec = {}
    order = []
    for rel, kind, data in scen["setup"]:
        parts = rel.split("/")
        for i in range(1, len(parts)):
            anc = "/".join(parts[:i])
            if anc not in spec:
                spec[anc] = ("dir", None)
                order.append(anc)
        if rel not in spec:
            order.append(rel)
        spec[rel] = (kind, data)
    abs_spec = {ROOT + "/" + rel: spec[rel] for rel in spec}
    abs_spec["/"] = ("dir", None)
    abs_spec["/tmp"] = ("dir", None)
    abs_spec[ROOT] = ("dir", None)

    def resolve(path, depth=0):
        if depth > 40:
            return None
        parts = [p for p in path.split("/") if p]
        current = ""
        for i, part in enumerate(parts):
            current += "/" + part
            entry = abs_spec.get(current)
            if entry and entry[0] == "link":
                target = entry[1]
                if not target.startswith("/"):
                    target = current.rsplit("/", 1)[0] + "/" + target
                rest = "/".join(parts[i + 1:])
                joined = target + ("/" + rest if rest else "")
                norm = []
                for p in joined.split("/"):
                    if p in ("", "."):
                        continue
                    if p == "..":
                        if norm:
                            norm.pop()
                    else:
                        norm.append(p)
                return resolve("/" + "/".join(norm), depth + 1)
        if path in abs_spec:
            return path
        return None

    entries = []
    for rel in order:
        kind, data = spec[rel]
        path = ROOT + "/" + rel
        real = resolve(path)
        entries.append((path, KIND_CODE[kind],
                        B(data) if kind == "file" else b"",
                        B(data) if kind == "link" else b"",
                        real is not None, real or ""))
    return entries


def scen_cwd(scen):
    return ROOT + "/" + scen.get("cwd", "work")


def direct_path(scen):
    path = scen["path"]
    if path.startswith("/") or path in (".", ""):
        return path
    return scen_cwd(scen) + "/" + path


def scenario_ml(scen, idx):
    label = scen["label"]
    L = ml_str(label)
    lines = [f"let case_{idx} () =", "  reset ();"]
    for rel, kind, data in scen["setup"]:
        if kind == "dir":
            lines.append(f"  setup_dir {ml_str(rel)};")
        elif kind == "file":
            lines.append(f"  setup_file {ml_str(rel)} {ml_str(data)};")
        elif kind == "link":
            lines.append(f"  setup_link {ml_str(rel)} {ml_str(data)};")
        else:
            lines.append(f"  setup_fifo {ml_str(rel)};")
    decisions = scen.get("decisions", [])
    lines.append("  decisions := [%s];"
                 % "; ".join(ml_bool(d) for d in decisions))
    lines.append(f"  format_mode := {scen.get('format_mode', 0)};")
    lines.append(f"  format_content := {ml_str(scen.get('format_content', ''))};")
    cwd = ml_str(scen_cwd(scen))
    op = scen["op"]
    if op == "edit":
        fn = "T.Edit.execute_locked" if scen.get("locked") else "T.Edit.execute"
        lines += [
            f"  let result = {fn} ~cwd:{cwd} ~authorize "
            f"~allows_read:{ml_bool(scen.get('allows_read', False))} "
            f"~format_file",
            f"      {{ T.Edit.path = {ml_str(scen['path'])}; "
            f"old_string = {ml_str(scen['old'])}; "
            f"new_string = {ml_str(scen['new'])}; "
            f"replace_all = {ml_bool(scen.get('replace_all', False))} }} in",
            f"  (match result with",
            f"   | Ok r ->",
            f"       line {L} \"ok\"; line {L} r.output; "
            f"line {L} r.resource; line_int {L} r.replacements;",
            f"       show_diff {L} r.diff",
            f"   | Error message -> line {L} \"error\"; line {L} message);",
            f"  show_logs {L};",
            f"  snapshot {L}",
        ]
    elif op == "write":
        fn = "T.Write.execute_locked" if scen.get("locked") else "T.Write.execute"
        lines += [
            f"  let result = {fn} ~cwd:{cwd} ~authorize ~format_file",
            f"      {{ T.Write.path = {ml_str(scen['path'])}; "
            f"content = {ml_str(scen['content'])} }} in",
            f"  (match result with",
            f"   | Ok r ->",
            f"       line {L} \"ok\"; line {L} r.output; "
            f"line {L} r.resource; line_bool {L} r.existed;",
            f"       show_diff {L} r.diff",
            f"   | Error message -> line {L} \"error\"; line {L} message);",
            f"  show_logs {L};",
            f"  snapshot {L}",
        ]
    elif op == "perm":
        opt = ""
        if scen.get("project"):
            opt += f" ~project_directory:{ml_str(scen['project'])}"
        if scen.get("home"):
            opt += f" ~home:{ml_str(scen['home'])}"
        metadata = scen.get("metadata") or [("filepath", scen["path"]),
                                            ("parentDir", "/")]
        meta_ml = "[" + "; ".join(
            f"({ml_str(k)}, {ml_str(v)})" for k, v in metadata) + "]"
        lines += [
            f"  let target = T.resolve_target ~cwd:{cwd}{opt} "
            f"{ml_str(scen['path'])} in",
            f"  line {L} target.absolute;",
            f"  line {L} target.resource;",
            f"  line_bool {L} target.external_;",
            f"  (match target.external_directory with",
            f"   | None -> line {L} \"no-external\"",
            f"   | Some e ->",
            f"       line {L} e.File_access.action;",
            f"       line {L} e.directory;",
            f"       line {L} e.resource;",
            f"       line {L} (match e.save with Some s -> s | None -> \"none\"));",
            f"  (match T.external_request target with",
            f"   | None -> line {L} \"no-external-request\"",
            f"   | Some r -> show_request {ml_str(label + '.ext')} r);",
            f"  (match T.external_request ~metadata:{meta_ml} target with",
            f"   | None -> line {L} \"no-external-request\"",
            f"   | Some r -> show_request {ml_str(label + '.extmeta')} r);",
            f"  show_request {ml_str(label + '.edit')} "
            f"(T.edit_request target None);",
            f"  show_request {ml_str(label + '.editpreview')} "
            f"(T.edit_request target "
            f"(Some (T.file_diff target.resource \"before\\n\" \"after\\n\")));",
            f"  show_requests {ml_str(label + '.perm')} "
            f"(T.permission_requests ~cwd:{cwd} {ml_str(scen['path'])} None);",
            f"  show_requests {ml_str(label + '.editperm')} "
            f"(T.Edit.permission_requests ~cwd:{cwd} "
            f"{{ T.Edit.path = {ml_str(scen['path'])}; old_string = \"x\"; "
            f"new_string = \"y\"; replace_all = false }});",
            f"  show_requests {ml_str(label + '.writeperm')} "
            f"(T.Write.permission_requests ~cwd:{cwd} "
            f"{{ T.Write.path = {ml_str(scen['path'])}; content = \"x\" }})",
        ]
    elif op in ("commit_text", "commit_formatted"):
        lines.append(
            f"  let target = T.resolve_target ~cwd:{cwd} "
            f"{ml_str(scen['path'])} in")
        if op == "commit_text":
            lines += [
                f"  (match (try Ok (T.commit_text target "
                f"{ml_str(scen['content'])})",
                f"          with Unix.Unix_error _ | Sys_error _ -> Error ()) with",
                f"   | Ok (existed, bom) -> line {L} \"ok\"; "
                f"line_bool {L} existed; line_bool {L} bom",
                f"   | Error () -> line {L} \"error\");",
            ]
        else:
            lines += [
                f"  (match (try Ok (T.commit_formatted target "
                f"{ml_str(scen['content'])} format_file)",
                f"          with Unix.Unix_error _ | Sys_error _ -> Error ()) with",
                f"   | Ok (existed, formatted) -> line {L} \"ok\"; "
                f"line_bool {L} existed;",
                f"       line {L} (match formatted with Some t -> t | None -> \"none\")",
                f"   | Error () -> line {L} \"error\");",
                f"  show_logs {L};",
            ]
        lines.append(f"  snapshot {L}")
    elif op == "read_whole":
        lines += [
            f"  (match (try Ok (T.read_whole {ml_str(direct_path(scen))})",
            f"          with",
            f"          | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->",
            f"              Error 1",
            f"          | Unix.Unix_error _ | Sys_error _ -> Error 2) with",
            f"   | Ok content -> line {L} \"ok\"; line {L} content",
            f"   | Error cls -> line {L} \"error\"; line_int {L} cls)",
        ]
    elif op == "write_whole":
        lines += [
            f"  (match (try Ok (T.write_whole {ml_str(direct_path(scen))} "
            f"{ml_str(scen['content'])})",
            f"          with Unix.Unix_error _ | Sys_error _ -> Error ()) with",
            f"   | Ok () -> line {L} \"ok\"",
            f"   | Error () -> line {L} \"error\");",
            f"  snapshot {L}",
        ]
    elif op == "mkdir_p":
        lines += [
            f"  (match (try Ok (T.mkdir_p {ml_str(direct_path(scen))})",
            f"          with Unix.Unix_error _ | Sys_error _ -> Error ()) with",
            f"   | Ok () -> line {L} \"ok\"",
            f"   | Error () -> line {L} \"error\");",
            f"  snapshot {L}",
        ]
    else:
        raise ValueError(op)
    return lines


def scenario_sla(scen, idx):
    label = scen["label"]
    L = sla_str(label)
    lines = [f"fn h_case_{idx}() {{",
             "    let host: TeHost = h_host_new();"]
    for path, kind, content, target, has_real, real in scenario_entries(scen):
        lines.append(
            f"    h_add(&host, {sla_str(path)}, {kind}, {sla_str(content)}, "
            f"{sla_str(target)}, {sla_bool(has_real)}, {sla_str(real)});")
    for d in scen.get("decisions", []):
        lines.append(f"    host.decisions.push({sla_bool(d)});")
    lines.append(f"    host.format_mode = {scen.get('format_mode', 0)};")
    lines.append("    host.format_content = %s;"
                 % sla_str(scen.get("format_content", "")))
    cwd = sla_str(scen_cwd(scen))
    op = scen["op"]
    if op == "edit":
        fn = ("te_edit_execute_locked" if scen.get("locked")
              else "te_edit_execute")
        lines += [
            f"    let result: TeEditResult = {fn}(&host, {cwd}, "
            f"{sla_bool(scen.get('allows_read', False))}, TeEditInput {{",
            f"        path: {sla_str(scen['path'])}, "
            f"old_string: {sla_str(scen['old'])},",
            f"        new_string: {sla_str(scen['new'])}, "
            f"replace_all: {sla_bool(scen.get('replace_all', False))} }});",
            f"    if result.ok {{",
            f"        h_line({L}, te_s(\"ok\"));",
            f"        h_line({L}, result.output);",
            f"        h_line({L}, result.resource);",
            f"        h_line_int({L}, result.replacements);",
            f"        h_show_diff({L}, result.diff);",
            f"    }} else {{",
            f"        h_line({L}, te_s(\"error\"));",
            f"        h_line({L}, result.error);",
            f"    }};",
            f"    h_show_logs({L}, &host);",
            f"    h_snapshot({L}, &host);",
        ]
    elif op == "write":
        fn = ("te_write_execute_locked" if scen.get("locked")
              else "te_write_execute")
        lines += [
            f"    let result: TeWriteResult = {fn}(&host, {cwd}, "
            f"TeWriteInput {{ path: {sla_str(scen['path'])}, "
            f"content: {sla_str(scen['content'])} }});",
            f"    if result.ok {{",
            f"        h_line({L}, te_s(\"ok\"));",
            f"        h_line({L}, result.output);",
            f"        h_line({L}, result.resource);",
            f"        h_line_bool({L}, result.existed);",
            f"        h_show_diff({L}, result.diff);",
            f"    }} else {{",
            f"        h_line({L}, te_s(\"error\"));",
            f"        h_line({L}, result.error);",
            f"    }};",
            f"    h_show_logs({L}, &host);",
            f"    h_snapshot({L}, &host);",
        ]
    elif op == "perm":
        has_project = scen.get("project") is not None
        has_home = scen.get("home") is not None
        metadata = scen.get("metadata") or [("filepath", scen["path"]),
                                            ("parentDir", "/")]
        lines += [
            f"    let target: TeTarget = te_resolve_target(&host, {cwd}, "
            f"{sla_bool(has_project)}, {sla_str(scen.get('project') or '')}, "
            f"{sla_bool(has_home)}, {sla_str(scen.get('home') or '')}, "
            f"{sla_str(scen['path'])});",
            f"    h_line({L}, target.absolute);",
            f"    h_line({L}, target.resource);",
            f"    h_line_bool({L}, target.external_);",
            f"    if target.has_external_directory {{",
            f"        h_line({L}, target.external_directory.action);",
            f"        h_line({L}, target.external_directory.directory);",
            f"        h_line({L}, target.external_directory.resource);",
            f"        if target.external_directory.has_save {{",
            f"            h_line({L}, target.external_directory.save);",
            f"        }} else {{ h_line({L}, te_s(\"none\")); }};",
            f"    }} else {{ h_line({L}, te_s(\"no-external\")); }};",
            f"    match te_external_request(false, Vec::new(), target) {{",
            f"        Some(r) => {{ h_show_request({sla_str(label + '.ext')}, r); }},",
            f"        None => {{ h_line({L}, te_s(\"no-external-request\")); }}",
            f"    }}",
            f"    let metadata: Vec<TeStrPair> = Vec::new();",
        ]
        for k, v in metadata:
            lines.append(
                f"    metadata.push(TeStrPair {{ key: {sla_str(k)}, "
                f"value: {sla_str(v)} }});")
        lines += [
            f"    match te_external_request(true, metadata, target) {{",
            f"        Some(r) => {{ h_show_request({sla_str(label + '.extmeta')}, r); }},",
            f"        None => {{ h_line({L}, te_s(\"no-external-request\")); }}",
            f"    }}",
            f"    h_show_request({sla_str(label + '.edit')}, "
            f"te_edit_request(target, false, te_empty_diff()));",
            f"    h_show_request({sla_str(label + '.editpreview')}, "
            f"te_edit_request(target, true, "
            f"te_file_diff(TeStatus::Modified, target.resource, "
            f"te_s(\"before\\n\"), te_s(\"after\\n\"))));",
            f"    let perm: Vec<TePermRequest> = te_permission_requests("
            f"&host, {cwd}, {sla_str(scen['path'])}, false, te_empty_diff());",
            f"    h_show_requests({sla_str(label + '.perm')}, &perm);",
            f"    let editperm: Vec<TePermRequest> = "
            f"te_edit_permission_requests(&host, {cwd}, TeEditInput {{",
            f"        path: {sla_str(scen['path'])}, old_string: te_s(\"x\"),",
            f"        new_string: te_s(\"y\"), replace_all: false }});",
            f"    h_show_requests({sla_str(label + '.editperm')}, &editperm);",
            f"    let writeperm: Vec<TePermRequest> = "
            f"te_write_permission_requests(&host, {cwd}, TeWriteInput {{",
            f"        path: {sla_str(scen['path'])}, content: te_s(\"x\") }});",
            f"    h_show_requests({sla_str(label + '.writeperm')}, &writeperm);",
        ]
    elif op in ("commit_text", "commit_formatted"):
        lines.append(
            f"    let target: TeTarget = te_resolve_target(&host, {cwd}, "
            f"false, str_empty(), false, str_empty(), "
            f"{sla_str(scen['path'])});")
        if op == "commit_text":
            lines += [
                f"    let commit: TeCommit = te_commit_text(&host, target, "
                f"{sla_str(scen['content'])});",
                f"    if commit.err == 0 {{",
                f"        h_line({L}, te_s(\"ok\"));",
                f"        h_line_bool({L}, commit.existed);",
                f"        h_line_bool({L}, commit.bom);",
                f"    }} else {{ h_line({L}, te_s(\"error\")); }};",
            ]
        else:
            lines += [
                f"    let commit: TeCommitFormatted = "
                f"te_commit_formatted(&host, target, "
                f"{sla_str(scen['content'])});",
                f"    if commit.err == 0 {{",
                f"        h_line({L}, te_s(\"ok\"));",
                f"        h_line_bool({L}, commit.existed);",
                f"        if commit.has_formatted {{",
                f"            h_line({L}, commit.formatted);",
                f"        }} else {{ h_line({L}, te_s(\"none\")); }};",
                f"    }} else {{ h_line({L}, te_s(\"error\")); }};",
                f"    h_show_logs({L}, &host);",
            ]
        lines.append(f"    h_snapshot({L}, &host);")
    elif op == "read_whole":
        lines += [
            f"    let read: TeRead = te_host_read(&host, "
            f"{sla_str(direct_path(scen))});",
            f"    if read.err == 0 {{",
            f"        h_line({L}, te_s(\"ok\"));",
            f"        h_line({L}, read.content);",
            f"    }} else {{",
            f"        h_line({L}, te_s(\"error\"));",
            f"        h_line_int({L}, read.err);",
            f"    }};",
        ]
    elif op == "write_whole":
        lines += [
            f"    let err: i64 = te_host_write(&host, "
            f"{sla_str(direct_path(scen))}, {sla_str(scen['content'])});",
            f"    if err == 0 {{ h_line({L}, te_s(\"ok\")); }}",
            f"    else {{ h_line({L}, te_s(\"error\")); }};",
            f"    h_snapshot({L}, &host);",
        ]
    elif op == "mkdir_p":
        lines += [
            f"    let err: i64 = te_host_mkdir_p(&host, "
            f"{sla_str(direct_path(scen))});",
            f"    if err == 0 {{ h_line({L}, te_s(\"ok\")); }}",
            f"    else {{ h_line({L}, te_s(\"error\")); }};",
            f"    h_snapshot({L}, &host);",
        ]
    else:
        raise ValueError(op)
    lines.append("}")
    return lines


def main():
    ml = [ML_PROLOGUE]
    sla = [SLA_PROLOGUE]
    # pure cases in chunks
    chunk = 24
    pure_fns_ml = []
    pure_fns_sla = []
    for start in range(0, len(PURE), chunk):
        part = PURE[start:start + chunk]
        name = "pure_%d" % (start // chunk)
        pure_fns_ml.append(name)
        pure_fns_sla.append("h_" + name)
        body = []
        for case in part:
            body += ["  " + line for line in pure_ml(case)]
        ml.append("let %s () =\n%s\n  ()" % (name, "\n".join(body)))
        body = []
        for j, case in enumerate(part):
            body += ["    " + line
                     for line in pure_sla(case, start + j)]
        sla.append("fn h_%s() {\n%s\n}" % (name, "\n".join(body)))
    for i, scen in enumerate(SCENARIOS):
        ml.append("\n".join(scenario_ml(scen, i)))
        sla.append("\n".join(scenario_sla(scen, i)))
    ml.append("let () =\n" + "\n".join(
        ["  %s ();" % name for name in pure_fns_ml] +
        ["  case_%d ();" % i for i in range(len(SCENARIOS))]))
    sla.append("fn main() {\n" + "\n".join(
        ["    %s();" % name for name in pure_fns_sla] +
        ["    h_case_%d();" % i for i in range(len(SCENARIOS))]) + "\n}")
    with open(os.path.join(HERE, "oracle_tool_edit.ml"), "w") as f:
        f.write("\n\n".join(ml) + "\n")
    with open(os.path.join(HERE, "tool_edit_harness.sla"), "w") as f:
        f.write("\n\n".join(sla) + "\n")
    print("pure=%d scenarios=%d" % (len(PURE), len(SCENARIOS)))


if __name__ == "__main__":
    main()
