# Assembly-time symbol isolation (plan B, AB5)

assemble.py merges crate sources into one .sla program, prefixing
every symbol defined in a file with `<module>__` and rewriting
references in that file, in direct importers, and (for symbols
defined exactly once in the closure) transitive users. Crate
sources are not modified (git diff on sla/crates stays empty).

Verified 2026-12-21: ai_loop + auth_login (duplicate al_s/al_eq/
al_str_mem) assemble to one program; dump-sa OK, bear build-asm
--object (SA_NO_INLINE=1), as/ld link, native run prints both
crates' lines. cli + config_load also dump-sa OK but build-asm
hits fn-size limit in config_load__cl_nested_filter (5535 > 5000)
when merged -- separate blocker, not a naming collision.

Usage:
  python3 sla/assembly/assemble.py out.sla <crate>... --main main.sla
  test_sla --dump-sa out.sla > out.sa
  SA_NO_INLINE=1 sa build-asm out.sa --object -o out.s
  # runtime.o from @extern lines of out.sa (see crate run scripts)
