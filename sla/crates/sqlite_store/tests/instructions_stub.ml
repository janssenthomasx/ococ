(* Stub face for lib/instructions.ml: canonical_json +
   instruction_hash (sha256 via Provider_bedrock stub face is
   replaced by a scripted hash: the oracle scripts the hash
   text per call so the SLA mirror, which computes the real
   sha256 of the same canonical text, is checked against
   values the oracle prints) and apply_hash_delta verbatim.
   NOTE: instruction_hash here computes sha256 through the
   same canonical_json; the digest itself comes from
   Sha256_stub (verbatim algorithm face). *)

let rec canonical_json = function
  | Json.Object fields ->
      let fields =
        List.sort (fun (a, _) (b, _) -> String.compare a b) fields
      in
      "{"
      ^ String.concat ","
          (List.map
             (fun (key, value) ->
               Json.to_string (Json.String key) ^ ":" ^ canonical_json value)
             fields)
      ^ "}"
  | value -> Json.to_string value

let instruction_hash value = Sha256_stub.sha256_hex (canonical_json value)

let apply_hash_delta values delta =
  List.fold_left
    (fun acc (key, value) ->
      match value with
      | `Removed -> List.remove_assoc key acc
      | `Hash hash -> (key, hash) :: List.remove_assoc key acc)
    values delta
