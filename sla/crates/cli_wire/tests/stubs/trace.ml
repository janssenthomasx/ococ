(* Trace sink shared by stubs and the oracle harness. Lines are
   collected in order; [flush_from] prints the not-yet-printed
   tail with the same escaping the SLA harness applies. When
   CW_TRACE_FILE is set every line is also appended to that file
   so forked grandchildren (v1 migration) can report back. *)

let lines_rev : string list ref = ref []

let add line =
  lines_rev := line :: !lines_rev;
  match Sys.getenv_opt "CW_TRACE_FILE" with
  | Some path -> (
      try
        let oc =
          open_out_gen [ Open_append; Open_creat ] 0o644 path
        in
        output_string oc (line ^ "\n");
        close_out oc
      with _ -> ())
  | None -> ()

let count () = List.length !lines_rev

let esc s =
  let clean =
    let rec go i =
      i >= String.length s
      || (let c = Char.code s.[i] in
          c >= 32 && c < 127 && c <> 92 && go (i + 1))
    in
    go 0
  in
  if clean then s
  else
    let buf = Buffer.create (String.length s) in
    String.iter
      (fun ch ->
        let c = Char.code ch in
        if c = 10 then Buffer.add_string buf "\\n"
        else if c = 13 then Buffer.add_string buf "\\r"
        else if c = 9 then Buffer.add_string buf "\\t"
        else if c = 92 then Buffer.add_string buf "\\\\"
        else if c >= 32 && c < 127 then Buffer.add_char buf ch
        else Buffer.add_string buf (Printf.sprintf "\\x%02x" c))
      s;
    Buffer.contents buf

let flush_from from =
  let lines = List.rev !lines_rev in
  List.iteri
    (fun i line -> if i >= from then print_endline (esc line))
    lines

let reset () = lines_rev := []
