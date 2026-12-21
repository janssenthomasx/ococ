type diagnostic_kind = Invalid | Conflict | Removed | Unsupported
type diagnostic = { kind : diagnostic_kind; path : string list; message : string }
type provider = { discovery : Json.t option; models : (string * Json.t) list option; settings : Json.t option; name : string option; env : string list option }
type t = { providers : (string * provider) list option; policies : Json.t option; extra : (string * Json.t) list; raw : Json.t; model : Model_ref.t option; commands : (string * Json.t) list option; plugins : Json.t list option; skills : Json.t list option; instructions : string list option; automations : bool option; env : (string * string) list option }
let empty = { providers=None; policies=None; extra=[]; raw=Json.Object []; model=None; commands=None; plugins=None; skills=None; instructions=None; automations=None; env=None }
let valid_color color =
  String.length color = 7 && color.[0] = '#'
  && String.for_all (fun c -> (c>='0'&&c<='9')||(c>='a'&&c<='f')||(c>='A'&&c<='F')) (String.sub color 1 6)
let substitute_env ~getenv text =
  let buf = Buffer.create (String.length text) in
  let len = String.length text in
  let rec loop i =
    if i >= len then Buffer.contents buf
    else if i + 5 <= len && String.sub text i 5 = "{env:" then
      match String.index_from_opt text i '}' with
      | Some close when close > i + 5 ->
          let name = String.sub text (i+5) (close-i-5) in
          Buffer.add_string buf (Option.value (getenv name) ~default:"");
          loop (close+1)
      | _ -> Buffer.add_char buf text.[i]; loop (i+1)
    else begin Buffer.add_char buf text.[i]; loop (i+1) end
  in loop 0
let decode json =
  match json with
  | Json.Object fields ->
      let providers = match List.assoc_opt "providers" fields with Some (Json.Object ps) -> Some (List.map (fun (k,_) -> (k, {discovery=None; models=None; settings=None; name=None; env=None})) ps) | _ -> None in
      Ok ({ providers; policies=List.assoc_opt "policies" fields; extra=fields; raw=json; model=None; commands=None; plugins=None; skills=None; instructions=None; automations=None; env=None }, [])
  | _ -> Error [ { kind=Invalid; path=["$"]; message="rejected configuration because its root is not an object" } ]
let merge infos =
  List.fold_left (fun acc info ->
    { providers=(match info.providers with Some _ as p -> p | None -> acc.providers);
      policies=(match info.policies with Some _ as p -> p | None -> acc.policies);
      extra=info.extra @ List.filter (fun (k,_) -> not (List.mem_assoc k info.extra)) acc.extra;
      raw=info.raw; model=info.model; commands=info.commands; plugins=info.plugins; skills=info.skills; instructions=info.instructions; automations=info.automations; env=info.env }) empty infos
let get _config _name = None
let info_to_json _config = Json.Object []
