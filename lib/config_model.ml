(* Mirrors schema/src/config/model.ts of opencode: ConfigModel
   Selection decodes a short "provider/model#variant" string or an
   explicit object into the same shape. Provider ids may not contain
   "/" or "#"; model and variant ids may not contain "#". *)

type selection = {
  provider_id : string;
  model : string;
  variant : string option;
}

let valid_provider_id value =
  value <> "" && not (String.exists (fun c -> c = '/' || c = '#') value)

let valid_model_id value =
  value <> "" && not (String.exists (fun c -> c = '#') value)

let valid_variant_id = valid_model_id

(* Short pattern: ^[^/#]+/[^#]+(?:#[^#]+)?$ *)
let decode_short input =
  match Model_ref.parse input with
  | Ok ref
    when valid_provider_id ref.provider_id && valid_model_id ref.model_id
         && (match ref.variant with
             | None -> true
             | Some variant -> valid_variant_id variant) ->
      Ok
        {
          provider_id = ref.provider_id;
          model = ref.model_id;
          variant = ref.variant;
        }
  | _ -> Error ("Invalid model selection: " ^ input)

let decode = function
  | Json.String input -> decode_short input
  | Json.Object _ as value -> (
      match
        ( Option.bind (Json.find "providerID" value) Json.as_string,
          Option.bind (Json.find "model" value) Json.as_string,
          Json.find "variant" value )
      with
      | Some provider_id, Some model, variant
        when valid_provider_id provider_id && valid_model_id model ->
          (match variant with
           | None -> Ok { provider_id; model; variant = None }
           | Some (Json.String variant) when valid_variant_id variant ->
               Ok { provider_id; model; variant = Some variant }
           | Some _ -> Error "Invalid model selection")
      | _ -> Error "Invalid model selection")
  | _ -> Error "Invalid model selection"
