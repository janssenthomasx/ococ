(* Verbatim extracts of lib/provider_openai.ml: json_to_string, field,
   string_field, float_field, sum_tokens, error type. *)
let rec json_to_string = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f ->
      if Float.is_integer f then Printf.sprintf "%.1f" f
      else Printf.sprintf "%g" f
  | Message.String s -> Json.to_string (Json.String s)
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_to_string items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> Json.to_string (Json.String k) ^ ":" ^ json_to_string v)
             fields)
      ^ "}"

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

let float_field name json =
  match field name json with
  | Some (Message.Int i) -> Some (float_of_int i)
  | Some (Message.Float f) -> Some f
  | _ -> None

let sum_tokens values =
  let present = List.filter_map (fun v -> v) values in
  match present with
  | [] -> None
  | _ -> Some (List.fold_left ( +. ) 0. present)

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  (* AIError.retryAfterMs: only QuotaExceeded / RateLimit /
     Provider-internal reasons carry it (provider-error.ts). *)
  retry_after_ms : int option;
  (* AIError.reason retention (error-retention.test.ts): the complete
     provider event/response body verbatim, the HTTP context it
     arrived on, and the decode cause for malformed frames. *)
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}
