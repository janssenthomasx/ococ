type provider_info = { id : string; name : string; json : Json.t }
type model_info = { id : string; name : string; json : Json.t }

type snapshot = {
  provider : provider_info;
  models : model_info list;
  environment : string list;
}

let provider_to_json (provider : provider_info) = provider.json
let model_to_json (model : model_info) = model.json

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.String text) -> Some text
  | _ -> None

let provider_of_json : Json.t -> provider_info option = function
  | Json.Object fields as value -> (
      match (string_field fields "id", string_field fields "name") with
      | Some id, Some name -> Some { id; name; json = value }
      | _ -> None)
  | _ -> None

let model_of_json : Json.t -> model_info option = function
  | Json.Object fields as value -> (
      match
        ( string_field fields "id",
          string_field fields "providerID",
          string_field fields "name" )
      with
      | Some id, Some _, Some name -> Some { id; name; json = value }
      | _ -> None)
  | _ -> None
