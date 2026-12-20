(* Verbatim copy of lib/model_ref.ml. *)
(* Mirrors Model.Ref in packages/schema/src/model.ts of opencode.
   A model reference is provider/model or provider/model#variant.
   The model id may itself contain slashes. Parsing and the error
   message follow the original exactly. *)

type t = {
  provider_id : string;
  model_id : string;
  variant : string option;
}

let make ~provider_id ~model_id ?variant () = { provider_id; model_id; variant }

let invalid input = Error ("Invalid model reference: " ^ input)

let contains_hash s =
  let rec go i = i < String.length s && (s.[i] = '#' || go (i + 1)) in
  go 0

let parse input =
  match String.index_opt input '/' with
  | None -> invalid input
  | Some provider_end when provider_end <= 0 -> invalid input
  | Some provider_end ->
      let provider_id = String.sub input 0 provider_end in
      let rest_start = provider_end + 1 in
      let variant_start =
        let rec find i =
          if i >= String.length input then None
          else if input.[i] = '#' then Some i
          else find (i + 1)
        in
        find rest_start
      in
      let model_id, variant =
        match variant_start with
        | None ->
            (String.sub input rest_start (String.length input - rest_start), None)
        | Some hash ->
            ( String.sub input rest_start (hash - rest_start),
              Some (String.sub input (hash + 1) (String.length input - hash - 1))
            )
      in
      if
        model_id = "" || contains_hash provider_id
        || (match variant with
            | Some v -> v = "" || contains_hash v
            | None -> false)
      then invalid input
      else Ok { provider_id; model_id; variant }

let parse_exn input =
  match parse input with Ok ref -> ref | Error message -> failwith message

let to_string ref =
  ref.provider_id ^ "/" ^ ref.model_id
  ^
  match ref.variant with None -> "" | Some variant -> "#" ^ variant

let equal a b =
  a.provider_id = b.provider_id && a.model_id = b.model_id
  && a.variant = b.variant

(* Model.parse in packages/core/src/model.ts: split at the first
   slash; no slash means the whole input is the provider and the
   model id is empty. Distinct from Ref.parse above. *)
let parse_model input =
  match String.index_opt input '/' with
  | None -> (input, "")
  | Some index ->
      ( String.sub input 0 index,
        String.sub input (index + 1) (String.length input - index - 1) )
