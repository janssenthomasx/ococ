(* Differential oracle for instruction_builtins. Run with
   TZ=UTC (runner sets it) so date_string parts are the UTC
   parts the harness injects. *)

open Instruction_builtins

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code >= 32 && code <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents b

let canon_entry (e : entry) =
  Printf.sprintf "(%s|%s|%s|%s)" (esc e.key) (esc e.value) (esc e.initial)
    (esc (e.changed e.value))

let canon_entries es =
  "[" ^ String.concat "," (List.map canon_entry es) ^ "]"

let local =
  {
    directory = "/work/proj";
    project_directory = "/work";
    git = true;
    platform = "linux";
    temporary = "/tmp/ococ";
  }

let local_nogit = { local with git = false; platform = "darwin" }

let () =
  List.iteri
    (fun i t -> Printf.printf "date %d [%s]\n" i (date_string t))
    [ 0.0; 1_700_000_000.0; 951_782_400.0; 4_102_444_800.0; 1_735_689_600.0; 1_234_567_890.0 ];
  let cwds =
    [
      ("none", None);
      ("same", Some { path = "/work/proj"; machine = None });
      ("other", Some { path = "/elsewhere"; machine = None });
      ("machine", Some { path = "/remote/dir"; machine = Some "devbox" });
      ("machine-samepath", Some { path = "/work/proj"; machine = Some "devbox" });
      ("empty-path", Some { path = ""; machine = None });
    ]
  in
  List.iter
    (fun (label, cwd) ->
      Printf.printf "env %s [%s]\n" label (esc (environment cwd local));
      Printf.printf "env-nogit %s [%s]\n" label (esc (environment cwd local_nogit)))
    cwds;
  let loaded = load ~now:1_700_000_000.0 local in
  Printf.printf "load %s\n" (canon_entries loaded);
  Printf.printf "initial [%s]\n" (esc (render_initial loaded));
  let loaded2 =
    load ~cwd:{ path = "/remote/dir"; machine = Some "devbox" }
      ~now:1_735_689_600.0 local
  in
  Printf.printf "load2 %s\n" (canon_entries loaded2);
  let any1, text1 = render_update ~previous:loaded loaded2 in
  Printf.printf "update1 %s [%s]\n" (if any1 then "true" else "false") (esc text1);
  let any2, text2 = render_update ~previous:loaded loaded in
  Printf.printf "update2 %s [%s]\n" (if any2 then "true" else "false") (esc text2);
  let any3, text3 = render_update ~previous:[] loaded in
  Printf.printf "update3 %s [%s]\n" (if any3 then "true" else "false") (esc text3);
  let loaded3 = load ~now:1_735_689_600.0 local in
  let any4, text4 = render_update ~previous:loaded loaded3 in
  Printf.printf "update4 %s [%s]\n" (if any4 then "true" else "false") (esc text4)
