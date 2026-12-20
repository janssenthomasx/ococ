(* Stub: lib/model_ref.ml parse surface, verbatim semantics. *)

type t = {
  provider_id : string;
  model_id : string;
  variant : string option;
}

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
