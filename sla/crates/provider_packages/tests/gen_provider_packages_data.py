#!/usr/bin/env python3
"""Mechanically extract the provider_packages table, aliases and
keyless allowlist from lib/provider_packages.ml into
src/provider_packages_data.sla (single literals; do not hand-edit
the generated file)."""
import re
import sys

src = open("lib/provider_packages.ml").read()
entries = re.findall(
    r'\(\s*"(@opencode[^"]+)",\s*\{\s*provider\s*=\s*"([^"]+)";\s*api\s*=\s*"([^"]+)";\s*auth\s*=\s*(\w+)\s*\}\s*\)',
    src,
)
tbl = src.split("let table")[1].split("(* Legacy paths")[0]
assert len(entries) == tbl.count('("@opencode'), (len(entries), tbl.count('("@opencode'))
aliases = re.findall(
    r'\(\s*"(@opencode[^"]+)",\s*"(@opencode[^"]+)"\s*\)',
    src.split("let aliases")[1].split("let all")[0],
)
kl = src.split("let keyless_allowlist")[1].split("let uses_api_key_auth")[0]
keyless = re.findall(r'"(@opencode[^"]+)"', kl)
auth_code = {"Api_key": 0, "Auth_token": 1, "Access_token": 2, "Sigv4": 3}
for name, prov, api, auth in entries:
    assert "\t" not in name + prov + api and auth in auth_code

table_text = "\n".join(f"{n}\t{p}\t{a}\t{auth_code[au]}" for n, p, a, au in entries)
alias_text = "\n".join(f"{a}\t{b}" for a, b in aliases)
keyless_text = "\n".join(keyless)


def lit(text):
    return '"' + text.replace("\\", "\\\\").replace('"', '\\"').replace("\t", "\\t").replace("\n", "\\n") + '"'


out = f"""// Generated provider package data (mechanically extracted from
// lib/provider_packages.ml by tests/gen_provider_packages_data.py;
// do not hand-edit). Table lines: name TAB provider TAB api TAB
// auth-code (0=Api_key 1=Auth_token 2=Access_token 3=Sigv4).
// Alias lines: name TAB target. Keyless: one name per line.

fn pp_table_text() -> Str {{ return str_from_string({lit(table_text)}); }}

fn pp_alias_text() -> Str {{ return str_from_string({lit(alias_text)}); }}

fn pp_keyless_text() -> Str {{ return str_from_string({lit(keyless_text)}); }}
"""
open("sla/crates/provider_packages/src/provider_packages_data.sla", "w").write(out)
print(f"entries={len(entries)} aliases={len(aliases)} keyless={len(keyless)}")
