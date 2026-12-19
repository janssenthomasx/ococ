(* Differential oracle for the config_model crate: prints the
   canonical lines from the OCaml originals (lib/config_model.ml
   with lib/model_ref.ml and lib/json.ml). *)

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

let sel_canon (r : Config_model.selection) =
  Printf.sprintf "(%s,%s,%s)" (esc r.provider_id) (esc r.model)
    (opt_esc r.variant)

let result_canon = function
  | Ok sel -> "OK " ^ sel_canon sel
  | Error e -> "ERR " ^ esc e

let short_inputs =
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
    "a/b/c#d";
    "p/#v";
    "p/m#";
    "a/b/c/d#e";
    "\xc3\xa9/m#v\xc3\xa9";
    "p/m\000\000x";
    "p\000x/m";
    " / ";
    "a//b#c";
    "a/b#";
    "a/b#c/d/e";
  ]

let js s = Json.String s

let objects =
  [
    Json.Object
      [
        ("providerID", js "anthropic");
        ("model", js "claude");
        ("variant", js "high");
      ];
    Json.Object [ ("providerID", js "anthropic"); ("model", js "claude") ];
    Json.Object [ ("model", js "claude") ];
    Json.Object [ ("providerID", js "anthropic") ];
    Json.Object
      [
        ("providerID", js "p"); ("model", js "m"); ("variant", Json.Number "1");
      ];
    Json.Object
      [ ("providerID", js "p"); ("model", js "m"); ("variant", Json.Bool true) ];
    Json.Object
      [ ("providerID", js "p"); ("model", js "m"); ("variant", Json.Null) ];
    Json.Object
      [
        ("providerID", js "p"); ("model", js "m"); ("variant", Json.Object []);
      ];
    Json.Object
      [
        ("providerID", js "p"); ("model", js "m"); ("variant", Json.Array []);
      ];
    Json.Object [ ("providerID", Json.Number "7"); ("model", js "m") ];
    Json.Object [ ("providerID", js "p"); ("model", Json.Bool false) ];
    Json.Object
      [
        ("providerID", js "good");
        ("providerID", js "bad#x");
        ("model", js "m");
      ];
    Json.Object
      [
        ("providerID", js "bad#x");
        ("providerID", js "good");
        ("model", js "m");
      ];
    Json.Object
      [
        ("providerID", js "p");
        ("model", js "m");
        ("variant", js "v1");
        ("variant", Json.Number "3");
      ];
    Json.Object
      [
        ("providerID", js "p");
        ("model", js "m");
        ("variant", Json.Number "3");
        ("variant", js "v1");
      ];
    Json.Object [];
    Json.Object [ ("providerID", js ""); ("model", js "m") ];
    Json.Object [ ("providerID", js "p"); ("model", js "") ];
    Json.Object
      [ ("providerID", js "p"); ("model", js "m"); ("variant", js "") ];
    Json.Object [ ("providerID", js "a/b"); ("model", js "m") ];
    Json.Object [ ("providerID", js "a#b"); ("model", js "m") ];
    Json.Object [ ("providerID", js "p"); ("model", js "a#b") ];
    Json.Object [ ("providerID", js "p"); ("model", js "a/b") ];
    Json.Object
      [ ("providerID", js "p"); ("model", js "m"); ("variant", js "a/b") ];
    Json.Object
      [ ("providerID", js "p"); ("model", js "m"); ("variant", js "a#b") ];
    Json.Object
      [
        ("providerID", js "p"); ("model", js "m"); ("extra", Json.Number "5");
      ];
    Json.Object
      [ ("model", js "m"); ("variant", js "v"); ("providerID", js "p") ];
    Json.Object [ ("providerid", js "p"); ("model", js "m") ];
    Json.Object [ ("providerID ", js "p"); ("model", js "m") ];
    Json.Object [ ("providerID", js "p\000\000"); ("model", js "m") ];
    Json.Object [ ("providerID", js "p"); ("model", js "\xc3\xa9") ];
    Json.Object
      [
        ("providerID", js "p"); ("model", js "m"); ("variant", js "v\xc3\xa9");
      ];
    Json.Object
      [
        ("providerID", js "p");
        ("model", js "m");
        ("variant", Json.Object [ ("x", Json.Number "1") ]);
      ];
  ]

let decode_values =
  [
    Json.Null;
    Json.Bool true;
    Json.Bool false;
    Json.Number "42";
    Json.Number "1e3";
    Json.Array [];
    Json.Array [ js "a/b" ];
    js "anthropic/claude#high";
    js "bad";
    js "";
    js "a/b/c";
  ]

let () =
  List.iteri
    (fun i input ->
      Printf.printf "S%d in=%s -> %s\n" i (esc input)
        (result_canon (Config_model.decode_short input)))
    short_inputs;
  List.iteri
    (fun i v ->
      Printf.printf "O%d -> %s\n" i (result_canon (Config_model.decode v)))
    objects;
  List.iteri
    (fun i v ->
      Printf.printf "D%d -> %s\n" i (result_canon (Config_model.decode v)))
    decode_values
