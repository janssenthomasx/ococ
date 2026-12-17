(* Cloexec audit regression: every pipe end at a spawn site is
   close-on-exec, so a concurrent/long-lived spawn cannot inherit
   another request's pipe write end and block its reader's EOF
   (the mcp_remote listen-stream hang). Deterministic probe: the
   child lists /proc/$$/fd; a lib spawn must show no fds beyond a
   plain create_process baseline (stdio only, modulo whatever the
   test harness itself inherited). Before the audit, capture
   helpers leaked their parent read/write ends into the child. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let script = "for f in /proc/$$/fd/*; do echo ${f##*/}; done"

let parse_fds text =
  text |> String.split_on_char '\n'
  |> List.filter_map (fun line ->
         int_of_string_opt (String.trim line))
  |> List.sort compare

let baseline () =
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process "sh" [| "sh"; "-c"; script |] Unix.stdin out_w
      Unix.stderr
  in
  Unix.close out_w;
  let buffer = Buffer.create 256 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    match Unix.read out_r chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes buffer chunk 0 n;
        loop ()
  in
  loop ();
  Unix.close out_r;
  ignore (Unix.waitpid [] pid);
  parse_fds (Buffer.contents buffer)

let () =
  if not (Sys.file_exists "/proc/self/fd") then begin
    print_endline "test_cloexec ok (no /proc, skipped)";
    exit 0
  end;
  let base = baseline () in
  check "baseline has stdio" (List.for_all (fun fd -> List.mem fd base) [ 0; 1; 2 ]);
  let argv = [ "sh"; "-c"; script ] in
  let expect name stdout =
    let fds = parse_fds stdout in
    check
      (name ^ " inherits no pipe ends (fds="
      ^ String.concat "," (List.map string_of_int fds)
      ^ " baseline="
      ^ String.concat "," (List.map string_of_int base)
      ^ ")")
      (fds = base)
  in
  let _, out, _ = Repository_cache.run_capture argv in
  expect "repository_cache.run_capture" out;
  let _, out, _ =
    Worktree.run_capture ~cwd:(Sys.getcwd ()) (Array.of_list argv)
  in
  expect "worktree.run_capture" out;
  let _, out, _ =
    Server_gap.run_capture_stdin (Array.of_list argv) "ignored"
  in
  expect "server_gap.run_capture_stdin" out;
  let _, out, _ = Server_gap.run_capture (Array.of_list argv) in
  expect "server_gap.run_capture" out;
  (match
     Formatter.run_capture ~getenv:(fun _ -> None) ~cwd:(Sys.getcwd ()) argv
   with
  | Some (_, out) -> expect "formatter.run_capture" out
  | None -> failwith "FAIL: formatter.run_capture returned None");
  (match Identity.run_command ~timeout_ms:10_000 argv with
  | Ok (_, out, _) -> expect "identity.run_command" out
  | Error () -> failwith "FAIL: identity.run_command error");
  let _, out = Oauth_exec.run_capture argv "ignored" in
  expect "oauth_exec.run_capture" out;
  (* Listening sockets are cloexec too: a spawned child must not
     keep the port bound after the parent closes it. *)
  let fd = Http_server.listen ~port:0 () in
  let flags =
    let ic =
      open_in (Printf.sprintf "/proc/self/fdinfo/%d" (Obj.magic fd : int))
    in
    let rec loop () =
      match input_line ic with
      | line ->
          if String.length line > 7 && String.sub line 0 6 = "flags:" then
            line
          else loop ()
      | exception End_of_file -> ""
    in
    let line = loop () in
    close_in ic;
    line
  in
  (* O_CLOEXEC = 02000000 octal; fdinfo flags are octal. *)
  let value =
    flags |> String.split_on_char '\t' |> List.rev |> List.hd
    |> String.trim |> int_of_string_opt |> Option.value ~default:0
  in
  check "http listener cloexec" (value land 0o2000000 <> 0);
  Unix.close fd;
  print_endline "test_cloexec ok"
