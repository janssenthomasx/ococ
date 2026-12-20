(* Stub for the api_with oracle: only the two
   Ai_request_transport functions lib/embedding.ml references,
   copied verbatim from lib/ai_request_transport.ml. *)

let merge_headers base overlay =
  let lower = String.lowercase_ascii in
  let kept =
    List.filter
      (fun (key, _) ->
        not (List.exists (fun (k, _) -> lower k = lower key) overlay))
      base
  in
  kept @ overlay

let embedding_chunks ~max_values ~model_id values =
  let cap =
    match max_values with
    | Some pick -> pick model_id
    | None -> None
  in
  match cap with
  | None -> [ values ]
  | Some cap when cap <= 0 -> [ values ]
  | Some cap ->
      let rec go acc rest =
        match rest with
        | [] -> List.rev acc
        | _ ->
            let rec take n xs =
              if n = 0 then ([], xs)
              else
                match xs with
                | [] -> ([], [])
                | x :: tl ->
                    let taken, remaining = take (n - 1) tl in
                    (x :: taken, remaining)
            in
            let chunk, remaining = take cap rest in
            go (chunk :: acc) remaining
      in
      go [] values
