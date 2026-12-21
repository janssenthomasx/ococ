(* Scripted-face Models_catalog: the record surface
   runner_routing reads; merge_json/merge_overlay/
   merge_headers are the real lib/models_catalog.ml logic. *)

type activation = Auto | Enabled | Disabled

type capabilities = {
  tools : bool;
  input : string list;
  temperature : bool option;
  reasoning_updates : bool option;
  reasoning_block_binding : bool option;
  tools_async : bool option;
  tools_freeform : string list option;
  tools_updates : string list;
  system_updates : bool option;
}

type variant = {
  id : string;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
}

type model_info = {
  id : string;
  model_id : string;
  provider_id : string;
  family : string option;
  package : string option;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  capabilities : capabilities;
  variants : variant list;
}

type provider_info = {
  id : string;
  integration_id : string option;
  activation : activation;
  package : string;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  identity : string option;
}

type snapshot = {
  provider : provider_info;
  models : model_info list;
  environment : string list;
}

type catalog = snapshot list

let rec merge_json base overlay =
  match (base, overlay) with
  | Json.Object left, Json.Object right ->
      let merged =
        List.fold_left
          (fun acc (key, value) ->
            match List.assoc_opt key acc with
            | Some existing ->
                List.map
                  (fun (k, v) ->
                    if k = key then (k, merge_json existing value)
                    else (k, v))
                  acc
            | None -> acc @ [ (key, value) ])
          left right
      in
      Json.Object merged
  | _, value -> value

let merge_overlay base overlay =
  match (base, overlay) with
  | None, value | value, None -> value
  | Some left, Some right -> Some (merge_json left right)

let merge_headers base overlay =
  match (base, overlay) with
  | None, value | value, None -> value
  | Some left, Some right ->
      Some
        (List.fold_left
           (fun acc (key, value) ->
             let lower = String.lowercase_ascii key in
             if
               List.exists
                 (fun (other, _) -> String.lowercase_ascii other = lower)
                 acc
             then
               List.map
                 (fun (other, old) ->
                   if String.lowercase_ascii other = lower then (key, value)
                   else (other, old))
                 acc
             else acc @ [ (key, value) ])
           left right)
