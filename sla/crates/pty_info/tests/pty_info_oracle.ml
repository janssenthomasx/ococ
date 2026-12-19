(* Differential oracle for the pty_info crate. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let base =
  [
    ("id", Json.String "pty_1");
    ("title", Json.String "shell");
    ("command", Json.String "bash");
    ("args", Json.Array [ Json.String "-l" ]);
    ("cwd", Json.String "/home/u");
    ("status", Json.String "running");
    ("pid", Json.Number "0");
  ]

let with_field fields key value =
  let rec go = function
    | [] -> [ (key, value) ]
    | (k, _) :: rest when k = key -> (key, value) :: rest
    | pair :: rest -> pair :: go rest
  in
  Json.Object (go fields)

let without_field fields key =
  Json.Object (List.filter (fun (k, _) -> k <> key) fields)

let info_canon (info : Pty.info) =
  Printf.sprintf "(%s,%s,%s,[%s],%s,%s,%d,%s)" (esc info.id) (esc info.title)
    (esc info.command)
    (String.concat "," (List.map esc info.args))
    (esc info.cwd) (esc info.status) info.pid
    (match info.exit_code with Some c -> string_of_int c | None -> "-")

let decode_line tag value =
  Printf.printf "%s -> %s\n" tag
    (match Pty_info.decode value with
     | Ok info -> "Ok " ^ info_canon info
     | Error e -> "Error " ^ esc e)

let () =
  decode_line "D00" (Json.Object base);
  decode_line "D01" (with_field base "pid" (Json.Number "-1"));
  decode_line "D02" (with_field base "pid" (Json.Number "42"));
  decode_line "D03" (with_field base "status" (Json.String "exited"));
  decode_line "D04"
    (with_field (with_field base "status" (Json.String "exited") |> function
       | Json.Object f -> f
       | _ -> assert false)
       "exitCode" (Json.Number "3"));
  decode_line "D05" (with_field base "exitCode" (Json.Number "0"));
  decode_line "D06" (with_field base "exitCode" (Json.Number "-1"));
  decode_line "D07" (with_field base "exitCode" (Json.String "3"));
  decode_line "D08" (with_field base "exitCode" (Json.Number "2.0"));
  decode_line "D09" (with_field base "pid" (Json.Number "3.5"));
  decode_line "D10" (with_field base "pid" (Json.String "12"));
  decode_line "D11" (without_field base "title");
  decode_line "D12" (with_field base "id" (Json.String "pt"));
  decode_line "D13" (with_field base "id" (Json.String "pty"));
  decode_line "D14" (with_field base "id" (Json.String "PTY1"));
  decode_line "D15" (with_field base "status" (Json.String "Running"));
  decode_line "D16" (with_field base "status" (Json.String "done"));
  decode_line "D17" (without_field base "args");
  decode_line "D18" (with_field base "args" (Json.String "-l"));
  decode_line "D19" (with_field base "args" (Json.Array [ Json.Number "1" ]));
  decode_line "D20" (with_field base "args" (Json.Array []));
  decode_line "D21" (with_field base "command" (Json.String ""));
  decode_line "D22" (with_field base "pid" (Json.Number "9007199254740991"));
  decode_line "D23" (with_field base "pid" (Json.Number "1e3"));
  decode_line "D24" (with_field base "extra" (Json.String "x"));
  decode_line "D25" (Json.Array []);
  decode_line "D26" (Json.String "pty_1");
  decode_line "D27" (with_field base "id" (Json.Number "7"));
  decode_line "D28" (with_field base "cwd" Json.Null);
  decode_line "D29" (with_field base "exitCode" Json.Null)
