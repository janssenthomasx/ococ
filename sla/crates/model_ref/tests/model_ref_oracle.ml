(* Differential oracle for the model_ref crate: prints the canonical
   lines from the OCaml original (lib/model_ref.ml). Failure
   messages from parse_exn go to stderr as EXNMSG evidence (the SLA
   port cannot observe them; see sla/GAPS.md). *)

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

let opt_esc = function Some s -> esc s | None -> "-"

let ref_canon (r : Model_ref.t) =
  Printf.sprintf "(%s,%s,%s)" (esc r.provider_id) (esc r.model_id)
    (opt_esc r.variant)

let inputs =
  [
    "";
    "model";
    "/model";
    "provider/";
    "provider/model#";
    "provider/model#a#b";
    "pro#vider/model";
    "anthropic/claude-sonnet-4-5";
    "openrouter/anthropic/claude-sonnet-4.5#high";
    "a/b/c/d";
    "a/b#c/d";
    "a#/b";
    "#a/b";
    "a/#b";
    "a/b##";
    "/";
    "//";
    "a//b";
    "a/b#v#";
    "p/m\000x";
    "\xc3\xa9/m";
    "p/m\xc3\xa9#v\xc3\xa9";
    " p / m ";
    "a/b#c#d";
    "##";
    "#";
    "a#";
    "/#";
    "a/b\nc";
    "a\tb/c";
    "a\\b/c";
    "x/y#z";
  ]

let () =
  List.iteri
    (fun i input ->
      (match Model_ref.parse input with
      | Ok r ->
          Printf.printf "P%d in=%s -> OK %s ts=%s\n" i (esc input)
            (ref_canon r) (esc (Model_ref.to_string r))
      | Error e -> Printf.printf "P%d in=%s -> ERR %s\n" i (esc input) (esc e));
      let p, m = Model_ref.parse_model input in
      Printf.printf "M%d in=%s -> p=%s m=%s\n" i (esc input) (esc p) (esc m);
      (try
         let r = Model_ref.parse_exn input in
         Printf.printf "X%d in=%s -> OK ts=%s\n" i (esc input)
           (esc (Model_ref.to_string r))
       with Failure msg ->
         Printf.printf "X%d in=%s -> EXN\n" i (esc input);
         Printf.eprintf "EXNMSG X%d %s\n" i (esc msg)))
    inputs;
  let makes =
    [
      Model_ref.make ~provider_id:"p" ~model_id:"m" ();
      Model_ref.make ~provider_id:"p" ~model_id:"m" ~variant:"v" ();
      Model_ref.make ~provider_id:"" ~model_id:"" ();
      Model_ref.make ~provider_id:"p/x" ~model_id:"m#y" ~variant:"" ();
      Model_ref.make ~provider_id:"\xc3\xa9" ~model_id:"m\xc3\xa9"
        ~variant:"v\xc3\xa9" ();
    ]
  in
  List.iteri
    (fun j r ->
      Printf.printf "K%d %s ts=%s\n" j (ref_canon r)
        (esc (Model_ref.to_string r)))
    makes;
  let pairs =
    [
      ( Model_ref.make ~provider_id:"a" ~model_id:"b" (),
        Model_ref.make ~provider_id:"a" ~model_id:"b" ~variant:"" () );
      ( Model_ref.make ~provider_id:"a" ~model_id:"b" ~variant:"v" (),
        Model_ref.make ~provider_id:"a" ~model_id:"b" ~variant:"v" () );
      ( Model_ref.make ~provider_id:"a" ~model_id:"b" (),
        Model_ref.make ~provider_id:"a" ~model_id:"c" () );
      ( Model_ref.make ~provider_id:"" ~model_id:"" (),
        Model_ref.make ~provider_id:"" ~model_id:"" () );
      ( Model_ref.make ~provider_id:"a/b" ~model_id:"c" ~variant:"x#y" (),
        Model_ref.make ~provider_id:"a/b" ~model_id:"c" ~variant:"x#y" () );
      ( Model_ref.make ~provider_id:"a" ~model_id:"b" ~variant:"v" (),
        Model_ref.make ~provider_id:"a" ~model_id:"b" () );
    ]
  in
  List.iteri
    (fun k (a, b) ->
      Printf.printf "E%d a=%s b=%s eq=%d\n" k (ref_canon a) (ref_canon b)
        (if Model_ref.equal a b then 1 else 0))
    pairs
