type plan_kind = Discovered | Configured

type plan_item = {
  target : string;
  options : (string * Json.t) list;
  kind : plan_kind;
  name : string option;
}

type plan = { items : plan_item list; diagnostics : string list }

type loaded_plugin = {
  target : string;
  loaded : Plugin_js.loaded option;
  push_hook : bool;
  trig_kind : int;
  trig_text : string;
  trig_err : string;
}

type t = { wid : int; plugins : loaded_plugin list }

let plan_script : plan_item list ref = ref []

(* target -> (loaded, transforms json, push_hook, trig_kind, trig_text, trig_err) *)
let load_script :
    (string * (bool * string * bool * int * string * string)) list ref =
  ref []

let wid_counter = ref (-1)
let fingerprint_ref = ref ""
let fingerprint_traced = ref false

let trace_fingerprint () =
  if not !fingerprint_traced then begin
    fingerprint_traced := true;
    Trace.add ("plugin.fingerprint|" ^ !fingerprint_ref)
  end

let plan ~config_directories:_ ~config_directory:_ _entries =
  Trace.add ("plugin.plan|" ^ string_of_int (List.length !plan_script));
  { items = !plan_script; diagnostics = [] }

let is_local_path target =
  let starts prefix =
    String.length target >= String.length prefix
    && String.sub target 0 (String.length prefix) = prefix
  in
  starts "/" || starts "./" || starts "../" || Sys.file_exists target

let installed item ~directory ~name =
  { item with target = directory; name = Some name }

let plugins_of plan =
  List.map
    (fun (item : plan_item) ->
      match List.assoc_opt item.target !load_script with
      | Some (loaded, transforms_text, push_hook, trig_kind, trig_text, trig_err)
        ->
          let transforms =
            match Json.parse transforms_text with
            | Ok value -> value
            | Error _ -> Json.Object []
          in
          {
            target = item.target;
            loaded =
              (if loaded then
                 Some { Plugin_js.transforms; id = item.target }
               else None);
            push_hook;
            trig_kind;
            trig_text;
            trig_err;
          }
      | None ->
          {
            target = item.target;
            loaded = None;
            push_hook = false;
            trig_kind = 0;
            trig_text = "";
            trig_err = "";
          })
    plan.items

let load ~registry_seed plan =
  trace_fingerprint ();
  incr wid_counter;
  let wid = !wid_counter in
  Trace.add
    ("plugin.load|" ^ string_of_int wid ^ "|seed="
    ^ Json.to_string registry_seed);
  { wid; plugins = plugins_of plan }

let reload _previous plan =
  trace_fingerprint ();
  incr wid_counter;
  let wid = !wid_counter in
  Trace.add ("plugin.reload|" ^ string_of_int wid);
  { wid; plugins = plugins_of plan }

let retain wiring = Trace.add ("plugin.retain|" ^ string_of_int wiring.wid)

let dispose wiring =
  trace_fingerprint ();
  Trace.add ("plugin.dispose|" ^ string_of_int wiring.wid)

let has_hook_point wiring ~domain:_ ~name:_ =
  List.exists
    (fun plugin -> plugin.loaded <> None && plugin.push_hook)
    wiring.plugins

let trigger wiring ~domain:_ ~name:_ event =
  Trace.add ("push.trigger|" ^ Json.to_string event);
  let rec go edited = function
    | [] -> Ok edited
    | plugin :: rest ->
        if plugin.loaded <> None && plugin.push_hook then
          if plugin.trig_kind = 1 then Error plugin.trig_err
          else
            let next =
              match Json.parse plugin.trig_text with
              | Ok value -> value
              | Error _ -> edited
            in
            go next rest
        else go edited rest
  in
  go event wiring.plugins
