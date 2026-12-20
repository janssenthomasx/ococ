#!/usr/bin/env bash
# tool_web whole-mode differential: OCaml oracle (real
# lib/tool_web.ml + lib/json.ml + lib/mime.ml, extracted
# Permission.site face, scripted Http_engine stub) vs SLA
# port compiled natively (dump-sa -> build-asm whole ->
# as/ld -> native run). Every step capped at 120s. Exit 0
# iff canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_web"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ad3-evidence/tool_web}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_MAX_SOURCE_BYTES=200000000
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$WORK/"
cp "$REPO_ROOT/lib/mime.ml" "$WORK/"
cp "$REPO_ROOT/lib/tool_web.ml" "$WORK/"
cp "$CRATE/tests/tool_web_oracle.ml" "$WORK/"
cat > "$WORK/permission.ml" <<'EOF'
(* Extracted Permission.site face (lib/permission.ml), the
   only Permission entry point tool_web calls. *)
let site url =
  let lower = String.lowercase_ascii url in
  let scheme_len =
    if String.length lower > 8 && String.sub lower 0 8 = "https://"
    then Some 8
    else if String.length lower > 7 && String.sub lower 0 7 = "http://"
    then Some 7
    else None
  in
  match scheme_len with
  | None -> if String.contains url '*' || String.contains url '?' then [] else [ url ]
  | Some n ->
      let rec scan i =
        if i >= String.length url then i
        else
          match url.[i] with
          | '/' | '\\' | '?' | '#' -> i
          | '@' | '*' | ' ' | '\t' | '\n' | '\r' | '\011' | '\012' -> -1
          | _ -> scan (i + 1)
      in
      let stop = scan n in
      if stop <= n then
        if String.contains url '*' || String.contains url '?' then []
        else [ url ]
      else
        let origin = String.sub url 0 stop in
        [ origin; origin ^ "/*" ]
EOF
cat > "$WORK/http_engine.ml" <<'EOF'
(* Scripted Http_engine stub mirroring the SLA http_engine
   crate's he_collect semantics: spawn error passthrough,
   timed_out with empty raw, cap truncation with too_large. *)

type collected = {
  raw : string;
  stderr : string;
  status : Unix.process_status;
  timed_out : bool;
  too_large : bool;
  engine : string;
}

type script_entry = {
  spawn_error : string option;
  raw : string;
  stderr : string;
  status : Unix.process_status;
  timed_out : bool;
}

let script : script_entry list ref = ref []
let log : string list ref = ref []

let exit_code = function
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal -> 128 + signal
  | Unix.WSTOPPED signal -> 128 + signal

let request ~curl_path:_ ~method_ ~url ~headers ~body:_ ~redirects ~curl_argv
    ~deadline:_ ~cap () =
  let argv = curl_argv () in
  let headers_text =
    String.concat "|" (List.map (fun (n, v) -> n ^ ": " ^ v) headers)
  in
  log :=
    !log
    @ [
        Printf.sprintf
          "request method=%s url=%s headers=[%s] redirects=%d cap=%d argv=[%s]"
          method_ url headers_text redirects cap (String.concat "|" argv);
      ];
  match !script with
  | [] ->
      Ok
        {
          raw = "";
          stderr = "";
          status = Unix.WEXITED 0;
          timed_out = false;
          too_large = false;
          engine = "curl";
        }
  | entry :: rest -> (
      script := rest;
      match entry.spawn_error with
      | Some message -> Error message
      | None ->
          if entry.timed_out then
            Ok
              {
                raw = "";
                stderr = entry.stderr;
                status = entry.status;
                timed_out = true;
                too_large = false;
                engine = "curl";
              }
          else
            let too_large = String.length entry.raw > cap in
            let raw =
              if too_large then String.sub entry.raw 0 cap else entry.raw
            in
            Ok
              {
                raw;
                stderr = entry.stderr;
                status = entry.status;
                timed_out = false;
                too_large;
                engine = "curl";
              })
EOF
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/mime.ml" "$WORK/permission.ml" "$WORK/http_engine.ml" \
  "$WORK/tool_web.ml" "$WORK/tool_web_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 bash -c 'cd "$1" && "$2" "$1/oracle"' _ "$WORK" "$OCAMLRUN" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_web_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS tool_web whole-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL tool_web whole-mode differential" | tee "$EVIDENCE/verdict.txt"; head -80 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
