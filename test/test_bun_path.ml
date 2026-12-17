(* bun lookup: PATH first, then well-known install locations;
   deps agrees; free-model curl fallback is visible. *)
open Ocaml_opencode_lib

let fail msg = prerr_endline ("FAIL: " ^ msg); exit 1
let check name cond = if not cond then fail name

let mkdir_p dir =
  let rec go d =
    if d <> "" && d <> "." && not (Sys.file_exists d) then begin
      go (Filename.dirname d); Unix.mkdir d 0o755
    end
  in go dir

let write_exe path =
  mkdir_p (Filename.dirname path);
  let oc = open_out path in output_string oc "#!/bin/sh\nexit 0\n"; close_out oc;
  Unix.chmod path 0o755

let () =
  let root = Filename.temp_file "bun-path-" "" in
  Unix.unlink root; Unix.mkdir root 0o755;
  let home = Filename.concat root "home" in
  let getenv = function "HOME" -> Some home | _ -> None in
  (* nothing anywhere *)
  check "missing" (Bun_path.find ~path:"/nonexistent" ~getenv () = None);
  (* ~/.bun/bin off PATH *)
  let bun = Filename.concat home ".bun/bin/bun" in
  write_exe bun;
  check "home bun" (Bun_path.find ~path:"/nonexistent" ~getenv () = Some bun);
  check "present" (Bun_path.present ~path:"/nonexistent" ~getenv ());
  (* PATH wins over common locations *)
  let pathdir = Filename.concat root "pathbin" in
  let pathbun = Filename.concat pathdir "bun" in
  write_exe pathbun;
  check "path wins"
    (Bun_path.find ~path:pathdir ~getenv () = Some pathbun);
  (* BUN_INSTALL *)
  let alt = Filename.concat root "alt" in
  let altbun = Filename.concat alt "bin/bun" in
  write_exe altbun;
  let getenv2 = function
    | "HOME" -> Some (Filename.concat root "nohome")
    | "BUN_INSTALL" -> Some alt
    | _ -> None
  in
  check "bun_install"
    (Bun_path.find ~path:"/nonexistent" ~getenv:getenv2 () = Some altbun);
  (* non-executable file does not count *)
  let home2 = Filename.concat root "home2" in
  let plain = Filename.concat home2 ".bun/bin/bun" in
  mkdir_p (Filename.dirname plain);
  let oc = open_out plain in close_out oc; Unix.chmod plain 0o644;
  let getenv3 = function "HOME" -> Some home2 | _ -> None in
  check "not executable"
    (Bun_path.find ~path:"/nonexistent" ~getenv:getenv3 () = None);
  (* 0.1.13: deps never reports bun missing (sqrequest bundled);
     empty PATH first-run list must not mention bun. *)
  check "deps no bun"
    (let msg = Deps.first_run_message ~path:(Some "/nonexistent") () in
     let rec has i =
       i + 3 <= String.length msg
       && (String.sub msg i 3 = "bun" || has (i + 1))
     in
     not (has 0));
  (* free request detection for the fallback warning *)
  let req body url =
    Provider_transport.make_request ~url ~body ()
  in
  check "free model"
    (Provider_transport.is_free_request
       (req {|{"model":"muse-ember-1.1-free"}|} "https://opencode.ai/inference/openai/v1/responses"));
  check "big pickle"
    (Provider_transport.is_free_request (req {|{"model":"big-pickle"}|} "https://example.com/v1"));
  check "paid model"
    (not (Provider_transport.is_free_request
            (req {|{"model":"gpt-5"}|} "https://api.openai.com/v1/responses")));
  print_endline "test_bun_path ok"
