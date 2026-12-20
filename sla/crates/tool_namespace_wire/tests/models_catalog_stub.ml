(* Stub: lib/models_catalog.ml surface tool_namespace_wire uses
   (catalog/snapshot/provider/model_info/variant/cost shapes and
   cost_to_json with the real json_number %.15g semantics). *)

type cost = {
  tier_size : int option;
  input : float;
  output : float;
  cache_read : float;
  cache_write : float;
}

type variant = { id : string }

type model_info = {
  id : string;
  provider_id : string;
  type_ : string;
  family : string option;
  name : string;
  variants : variant list;
  released : float;
  cost : cost list;
  status : string;
  enabled : bool;
}

type provider_info = { id : string; name : string }

type snapshot = { provider : provider_info; models : model_info list }

type catalog = snapshot list

let json_number value =
  if Float.is_integer value && abs_float value < 9.007199254740992e15 then
    Json.Number (string_of_int (int_of_float value))
  else Json.Number (Printf.sprintf "%.15g" value)

let opt_field name encode = function
  | None -> []
  | Some value -> [ (name, encode value) ]

let cost_to_json cost =
  Json.Object
    (opt_field "tier"
       (fun size ->
         Json.Object
           [
             ("type", Json.String "context");
             ("size", json_number (float_of_int size));
           ])
       cost.tier_size
     @ [
         ("input", json_number cost.input);
         ("output", json_number cost.output);
         ( "cache",
           Json.Object
             [
               ("read", json_number cost.cache_read);
               ("write", json_number cost.cache_write);
             ] );
       ])
