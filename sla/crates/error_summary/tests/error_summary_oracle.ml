(* Differential oracle for the error_summary crate (C/J cases).
   Prints the canonical lines from the OCaml originals
   (lib/error_summary.ml over lib/message.ml's json type; the
   runner extracts that type verbatim into a Message module).
   The cyclic-error case (unconstructible in SLA, GAPS.md G7)
   goes to stderr as CYCLE evidence. *)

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

(* NaN sign/payload is unobservable in SLA (GAPS.md G6): both
   sides canonicalize NaN to 0x7ff8000000000000. Every non-NaN
   value is compared by exact bits. *)
let hexbits f =
  if f <> f then "7ff8000000000000"
  else Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let opt_esc = function Some s -> esc s | None -> "-"

let code_canon = function
  | Some (`String s) -> "S" ^ esc s
  | Some (`Number f) -> "N" ^ hexbits f
  | None -> "-"

let errno_canon = function Some f -> hexbits f | None -> "-"

let entry_canon (e : Error_summary.entry) =
  Printf.sprintf "E(type=%s,msg=%s,code=%s,errno=%s)" (esc e.type_)
    (opt_esc e.message) (code_canon e.code) (errno_canon e.errno)

let rec json_canon (j : Message.json) =
  match j with
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int v -> string_of_int v
  | Message.Float f -> "F" ^ hexbits f
  | Message.String s -> "S" ^ esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_canon items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ json_canon v) fields)
      ^ "}"

let print_case i e =
  let entries = Error_summary.from e in
  Printf.printf "C%d from=[%s] json=%s\n" i
    (String.concat ";" (List.map entry_canon entries))
    (json_canon (Error_summary.to_json e))

let chain n with_msg =
  let rec build i =
    if i >= n then None
    else
      Some
        (Error_summary.make
           ~name:(Printf.sprintf "e%d" i)
           ?message:
             (if with_msg then Some (Printf.sprintf "m%d" i) else None)
           ?cause:(build (i + 1)) ())
  in
  match build 0 with Some e -> e | None -> assert false

let () =
  print_case 0 None;
  print_case 1 (Some (Error_summary.make ~name:"Error" ~message:"" ()));
  let inner2 =
    Error_summary.make ~name:"Error" ~code:(`String "ECONNREFUSED")
      ~errno:(-61.0) ()
  in
  let outer2 =
    Error_summary.make ~name:"Error" ~message:"auth failed" ~cause:inner2 ()
  in
  print_case 2 (Some outer2);
  print_case 3
    (Some (Error_summary.make ~name:"NameN" ~tag:"TagT" ~message:"msg" ()));
  print_case 4 (Some (Error_summary.make ~name:"NameN" ~message:"msg" ()));
  print_case 5 (Some (Error_summary.make ~message:"msg" ()));
  print_case 6 (Some (Error_summary.make ~name:"NameN" ~tag:"" ()));
  print_case 7
    (Some
       (Error_summary.make ~name:"Error" ~message:"x" ~code:(`Number 2.25)
          ~errno:0.0 ()));
  print_case 8
    (Some
       (Error_summary.make ~name:"Error" ~code:(`Number 0.5) ~errno:(-0.0)
          ()));
  print_case 9
    (Some
       (Error_summary.make ~name:"Error" ~code:(`Number infinity)
          ~errno:1e300 ()));
  print_case 10
    (Some
       (Error_summary.make ~name:"Error" ~code:(`Number (0.0 /. 0.0)) ~errno:5e-324
          ()));
  print_case 11
    (Some (Error_summary.make ~name:"Error" ~code:(`String "") ()));
  print_case 12
    (Some
       (Error_summary.make ~name:"Error" ~message:"m" ~is_error:false ()));
  print_case 13 (Some (chain 10 false));
  print_case 14 (Some (chain 8 false));
  print_case 15 (Some (chain 9 false));
  let inner16 =
    Error_summary.make ~message:"" ~code:(`String "EPIPE") ~errno:32.5 ()
  in
  print_case 16
    (Some (Error_summary.make ~tag:"OuterTag" ~cause:inner16 ()));
  print_case 17 (Some (chain 10 true));
  List.iteri
    (fun j e ->
      Printf.printf "J%d %s\n" j (json_canon (Error_summary.entry_json e)))
    (Error_summary.from (Some outer2));
  (* Cyclic error: OCaml-only constructible (GAPS.md G7). *)
  let rec cyc : Error_summary.error =
    {
      name = Some "Cyc";
      tag = None;
      message = Some "loop";
      code = None;
      errno = None;
      cause = Some cyc;
      is_error = true;
    }
  in
  let entries = Error_summary.from (Some cyc) in
  Printf.eprintf "CYCLE from_len=%d entries=[%s] json=%s\n"
    (List.length entries)
    (String.concat ";" (List.map entry_canon entries))
    (json_canon (Error_summary.to_json (Some cyc)))
