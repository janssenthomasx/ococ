(* Mirror stub for lib/provider_mistral.ml: the surface
   provider_bedrock touches (tool_id_normalizer and its
   helpers) verbatim. The request type is scripted: [body]
   returns the scripted result so Vertex.mistral_body's
   transform is what the differential exercises. *)

let valid_tool_id id =
  String.length id = 9
  &&
  let rec go i =
    i = 9
    ||
    let c = id.[i] in
    ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9'))
    && go (i + 1)
  in
  go 0

let hash_tool_id value =
  let hash seed =
    let result = ref seed in
    String.iter
      (fun c ->
        result :=
          Int32.mul (Int32.logxor !result (Int32.of_int (Char.code c)))
            16777619l)
      value;
    let n = Int64.logand (Int64.of_int32 !result) 0xffffffffL in
    let digits = "0123456789abcdefghijklmnopqrstuvwxyz" in
    let rec go n acc =
      if n = 0L then acc
      else
        go (Int64.div n 36L)
          (String.make 1 digits.[Int64.to_int (Int64.rem n 36L)] ^ acc)
    in
    let s = if n = 0L then "0" else go n "" in
    if String.length s >= 7 then s
    else String.make (7 - String.length s) '0' ^ s
  in
  let joined =
    hash (Int64.to_int32 2166136261L) ^ hash (Int64.to_int32 2246822519L)
  in
  String.sub joined (String.length joined - 9) 9

let tool_id_normalizer ids =
  let used = Hashtbl.create 8 in
  List.iter (fun id -> if valid_tool_id id then Hashtbl.replace used id ()) ids;
  let normalized = Hashtbl.create 8 in
  fun id ->
    if valid_tool_id id then id
    else
      match Hashtbl.find_opt normalized id with
      | Some previous -> previous
      | None ->
          let attempt = ref 0 in
          let candidate = ref (hash_tool_id id) in
          while Hashtbl.mem used !candidate do
            incr attempt;
            candidate := hash_tool_id (Printf.sprintf "%s:%d" id !attempt)
          done;
          Hashtbl.replace used !candidate ();
          Hashtbl.replace normalized id !candidate;
          !candidate

type request = {
  scripted_body : (Message.json, Provider_openai.error) result;
}

let body request = request.scripted_body
