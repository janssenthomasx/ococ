(* Pure core decisions from opencode packages/ai (read as text only):
   src/cost.ts, src/protocols/utils/partial-json.ts,
   src/utils/sanitize.ts, src/tool-history.ts, src/route/endpoint.ts,
   src/schema/{events,tools}.ts and ResponseFold in src/schema.
   Provider protocol lowering lives in provider_*.ml; this module is
   the provider-neutral layer those adapters share. *)

(* --- Usage token helpers (schema/events.ts, protocols/shared.ts) --- *)

let subtract_tokens total part =
  match total with
  | None -> None
  | Some total -> Some (max 0. (total -. Option.value part ~default:0.))

let sum_tokens values =
  match List.filter_map Fun.id values with
  | [] -> None
  | present -> Some (List.fold_left ( +. ) 0. present)

let visible_output_tokens (usage : Turn.usage) =
  max 0.
    (Option.value usage.outputTokens ~default:0.
    -. Option.value usage.reasoningTokens ~default:0.)

(* --- ToolResultValue (schema/tools.ts, utils/tool-result.ts) --- *)

let tool_result_value ?result_type value =
  let kind =
    match result_type with
    | Some kind -> kind
    | None -> ( match value with Json.String _ -> "text" | _ -> "json")
  in
  Json.Object [ ("type", Json.String kind); ("value", value) ]

let is_tool_result_value = function
  | Json.Object fields -> (
      match (List.assoc_opt "type" fields, List.assoc_opt "value" fields) with
      | Some (Json.String "json"), Some _ -> true
      | Some (Json.String ("text" | "error")), Some (Json.String _) -> true
      | Some (Json.String "content"), Some (Json.Array items) ->
          List.for_all
            (function
              | Json.Object part -> (
                  match List.assoc_opt "type" part with
                  | Some (Json.String "text") ->
                      (match List.assoc_opt "text" part with
                       | Some (Json.String _) -> true
                       | _ -> false)
                  | Some (Json.String "file") ->
                      (match
                         ( List.assoc_opt "uri" part,
                           List.assoc_opt "mime" part )
                       with
                       | Some (Json.String _), Some (Json.String _) -> true
                       | _ -> false)
                  | _ -> false)
              | _ -> false)
            items
      | _ -> false)
  | _ -> false

(* --- sanitizeSurrogates (utils/sanitize.ts) ---
   JS strings are UTF-16; OCaml strings here are UTF-8 bytes, with a
   lone surrogate arriving as its CESU-8 encoding (ED A0..ED BF ..).
   A valid surrogate pair collapses to the astral character, a lone
   surrogate becomes U+FFFD, everything else is byte-identical. *)

let add_utf8 buf cp =
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else begin
    Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end

let sanitize_surrogates s =
  let len = String.length s in
  let buf = Buffer.create len in
  let decode i =
    let b0 = Char.code s.[i] in
    if b0 < 0x80 then Some (b0, 1)
    else if b0 land 0xe0 = 0xc0 && i + 1 < len then
      Some (((b0 land 0x1f) lsl 6) lor (Char.code s.[i + 1] land 0x3f), 2)
    else if b0 land 0xf0 = 0xe0 && i + 2 < len then
      Some
        ( ((b0 land 0x0f) lsl 12)
          lor ((Char.code s.[i + 1] land 0x3f) lsl 6)
          lor (Char.code s.[i + 2] land 0x3f),
          3 )
    else if b0 land 0xf8 = 0xf0 && i + 3 < len then
      Some
        ( ((b0 land 0x07) lsl 18)
          lor ((Char.code s.[i + 1] land 0x3f) lsl 12)
          lor ((Char.code s.[i + 2] land 0x3f) lsl 6)
          lor (Char.code s.[i + 3] land 0x3f),
          4 )
    else None
  in
  let rec go i =
    if i < len then
      match decode i with
      | None ->
          Buffer.add_char buf s.[i];
          go (i + 1)
      | Some (cp, width) ->
          if cp >= 0xd800 && cp <= 0xdbff then
            match if i + width < len then decode (i + width) else None with
            | Some (lo, width2) when lo >= 0xdc00 && lo <= 0xdfff ->
                add_utf8 buf
                  (0x10000 + ((cp - 0xd800) lsl 10) + (lo - 0xdc00));
                go (i + width + width2)
            | _ ->
                add_utf8 buf 0xfffd;
                go (i + width)
          else if cp >= 0xdc00 && cp <= 0xdfff then begin
            add_utf8 buf 0xfffd;
            go (i + width)
          end
          else begin
            Buffer.add_substring buf s i width;
            go (i + width)
          end
  in
  go 0;
  Buffer.contents buf

(* Unchanged nested values are shared, as in sanitize.ts: a clean
   subtree comes back physically identical. *)
let rec sanitize_json json =
  match json with
  | Json.String s ->
      let sanitized = sanitize_surrogates s in
      if sanitized = s then json else Json.String sanitized
  | Json.Array items ->
      let sanitized = List.map sanitize_json items in
      if List.for_all2 ( == ) sanitized items then json
      else Json.Array sanitized
  | Json.Object fields ->
      let sanitized =
        List.map
          (fun (key, value) -> (sanitize_surrogates key, sanitize_json value))
          fields
      in
      if
        List.for_all2
          (fun (k1, v1) (k2, v2) -> k1 = k2 && v1 == v2)
          sanitized fields
      then json
      else Json.Object sanitized
  | scalar -> scalar

(* --- partial JSON (protocols/utils/partial-json.ts) --- *)

module Allow = struct
  let str = 0b000000001
  let num = 0b000000010
  let arr = 0b000000100
  let obj = 0b000001000
  let null = 0b000010000
  let bool = 0b000100000
  let nan = 0b001000000
  let infinity = 0b010000000
  let neg_infinity = 0b100000000
  let inf = infinity lor neg_infinity
  let special = null lor bool lor inf lor nan
  let atom = str lor num lor special
  let collection = arr lor obj
  let all = atom lor collection
end

exception Partial_json of string
exception Malformed_json of string

let repair_json input =
  let buf = Buffer.create (String.length input + 8) in
  let len = String.length input in
  let quoted = ref false in
  let i = ref 0 in
  while !i < len do
    let c = input.[!i] in
    if not !quoted then begin
      Buffer.add_char buf c;
      if c = '"' then quoted := true;
      incr i
    end
    else if c = '"' then begin
      Buffer.add_char buf c;
      quoted := false;
      incr i
    end
    else if c = '\\' then begin
      let next = if !i + 1 < len then Some input.[!i + 1] else None in
      match next with
      | Some 'u'
        when !i + 5 < len
             && (let hex = String.sub input (!i + 2) 4 in
                 String.for_all
                   (fun h ->
                     (h >= '0' && h <= '9')
                     || (h >= 'a' && h <= 'f')
                     || (h >= 'A' && h <= 'F'))
                   hex) ->
          Buffer.add_substring buf input !i 6;
          i := !i + 6
      | Some n when String.contains "\"\\/bfnrtu" n ->
          Buffer.add_char buf '\\';
          Buffer.add_char buf n;
          i := !i + 2
      | _ ->
          Buffer.add_string buf "\\\\";
          incr i
    end
    else begin
      let code = Char.code c in
      if code <= 0x1f then
        Buffer.add_string buf (Printf.sprintf "\\u%04x" code)
      else Buffer.add_char buf c;
      incr i
    end
  done;
  Buffer.contents buf

let parse_partial ?(allow = Allow.all) json_string =
  let input =
    let s = json_string in
    let a = ref 0 and b = ref (String.length s) in
    while !a < !b && String.contains " \t\n\r" s.[!a] do incr a done;
    while !b > !a && String.contains " \t\n\r" s.[!b - 1] do decr b done;
    String.sub s !a (!b - !a)
  in
  if input = "" then raise (Failure (json_string ^ " is empty"));
  let try_complete s =
    Result.to_option (Json.parse s)
  in
  match try_complete input with
  | Some value -> value
  | None -> (
      let repaired = repair_json input in
      let repaired_value =
        if repaired <> input then try_complete repaired else None
      in
      match repaired_value with
      | Some value -> value
      | None ->
          let parse_fallback s =
            let length = String.length s in
            let index = ref 0 in
            let partial msg =
              raise
                (Partial_json
                   (Printf.sprintf "%s at position %d" msg !index))
            in
            let malformed msg =
              raise
                (Malformed_json
                   (Printf.sprintf "%s at position %d" msg !index))
            in
            let skip_blank () =
              while !index < length && String.contains " \n\r\t" s.[!index] do
                incr index
              done
            in
            let starts_with_at prefix =
              let plen = String.length prefix in
              !index + plen <= length
              && String.sub s !index plen = prefix
            in
            let rest_is_prefix_of word =
              let rest = String.sub s !index (length - !index) in
              String.length rest < String.length word
              && String.sub word 0 (String.length rest) = rest
            in
            let rec parse_any () =
              skip_blank ();
              if !index >= length then partial "Unexpected end of input";
              match s.[!index] with
              | '"' -> Json.String (parse_str ())
              | '{' -> parse_obj ()
              | '[' -> parse_arr ()
              | _ ->
                  if starts_with_at "null"
                     || (allow land Allow.null <> 0 && rest_is_prefix_of "null")
                  then begin
                    index := !index + 4;
                    Json.Null
                  end
                  else if starts_with_at "true"
                          || (allow land Allow.bool <> 0
                              && rest_is_prefix_of "true")
                  then begin
                    index := !index + 4;
                    Json.Bool true
                  end
                  else if starts_with_at "false"
                          || (allow land Allow.bool <> 0
                              && rest_is_prefix_of "false")
                  then begin
                    index := !index + 5;
                    Json.Bool false
                  end
                  else if starts_with_at "Infinity"
                          || (allow land Allow.infinity <> 0
                              && rest_is_prefix_of "Infinity")
                  then begin
                    index := !index + 8;
                    Json.Number "Infinity"
                  end
                  else if starts_with_at "-Infinity"
                          || (allow land Allow.neg_infinity <> 0
                              && length - !index > 1
                              && rest_is_prefix_of "-Infinity")
                  then begin
                    index := !index + 9;
                    Json.Number "-Infinity"
                  end
                  else if starts_with_at "NaN"
                          || (allow land Allow.nan <> 0
                              && rest_is_prefix_of "NaN")
                  then begin
                    index := !index + 3;
                    Json.Number "NaN"
                  end
                  else parse_num ()
            and parse_str () =
              let start = !index in
              let escape = ref false in
              incr index;
              while
                !index < length
                && (s.[!index] <> '"'
                   || (!escape && s.[!index - 1] = '\\'))
              do
                escape := if s.[!index] = '\\' then not !escape else false;
                incr index
              done;
              let decode text =
                match try_complete text with
                | Some (Json.String value) -> value
                | _ -> malformed "invalid string"
              in
              if !index < length && s.[!index] = '"' then begin
                let text =
                  String.sub s start
                    (!index + 1 - start - if !escape then 1 else 0)
                in
                incr index;
                decode text
              end
              else if allow land Allow.str <> 0 then
                let upto = !index - if !escape then 1 else 0 in
                try decode (String.sub s start (upto - start) ^ "\"")
                with Malformed_json _ ->
                  let last =
                    match String.rindex_opt s '\\' with
                    | Some i -> i
                    | None -> start
                  in
                  decode (String.sub s start (last - start) ^ "\"")
              else partial "Unterminated string literal"
            and parse_obj () =
              incr index;
              skip_blank ();
              let fields = ref [] in
              let rec loop () =
                if !index < length && s.[!index] = '}' then begin
                  incr index;
                  Json.Object (List.rev !fields)
                end
                else begin
                  skip_blank ();
                  if !index >= length && allow land Allow.obj <> 0 then
                    Json.Object (List.rev !fields)
                  else begin
                    let key = parse_str () in
                    skip_blank ();
                    incr index;
                    let value =
                      try parse_any ()
                      with Partial_json _ | Malformed_json _ as e ->
                        if allow land Allow.obj <> 0 then
                          raise (Partial_json "object-tail")
                        else raise e
                    in
                    fields :=
                      (key, value)
                      :: List.remove_assoc key !fields;
                    skip_blank ();
                    if !index < length && s.[!index] = ',' then incr index;
                    loop ()
                  end
                end
              in
              try loop ()
              with Partial_json _ | Malformed_json _ as e ->
                if allow land Allow.obj <> 0 then
                  Json.Object (List.rev !fields)
                else
                  match e with
                  | Partial_json _ ->
                      partial "Expected '}' at end of object"
                  | _ -> raise e
            and parse_arr () =
              incr index;
              let items = ref [] in
              let rec loop () =
                if !index < length && s.[!index] = ']' then begin
                  incr index;
                  Json.Array (List.rev !items)
                end
                else begin
                  let value = parse_any () in
                  items := value :: !items;
                  skip_blank ();
                  if !index < length && s.[!index] = ',' then incr index;
                  loop ()
                end
              in
              try loop ()
              with Partial_json _ | Malformed_json _ as e ->
                if allow land Allow.arr <> 0 then
                  Json.Array (List.rev !items)
                else
                  match e with
                  | Partial_json _ ->
                      partial "Expected ']' at end of array"
                  | _ -> raise e
            and parse_num () =
              if !index = 0 then begin
                if s = "-" then malformed "Not sure what '-' is";
                match try_complete s with
                | Some value -> value
                | None ->
                    if allow land Allow.num <> 0 then
                      match String.rindex_opt s 'e' with
                      | Some e -> (
                          match try_complete (String.sub s 0 e) with
                          | Some value -> value
                          | None -> malformed "invalid number")
                      | None -> malformed "invalid number"
                    else malformed "invalid number"
              end
              else begin
                let start = !index in
                if s.[!index] = '-' then incr index;
                while
                  !index < length
                  && not (String.contains ",]}" s.[!index])
                do
                  incr index
                done;
                if !index = length && allow land Allow.num = 0 then
                  partial "Unterminated number literal";
                let text = String.sub s start (!index - start) in
                match try_complete text with
                | Some value -> value
                | None ->
                    if text = "-" then partial "Not sure what '-' is";
                    (match String.rindex_opt s 'e' with
                     | Some e when e > start -> (
                         match
                           try_complete (String.sub s start (e - start))
                         with
                         | Some value -> value
                         | None -> malformed "invalid number")
                     | _ -> malformed "invalid number")
              end
            in
            parse_any ()
          in
          try parse_fallback input
          with (Partial_json _ | Malformed_json _) as e ->
            if repaired <> input then parse_fallback repaired else raise e)

(* --- estimateCost (cost.ts) --- *)

type fact = Fact_string of string | Fact_number of float | Fact_bool of bool

type cost_usage = {
  input_tokens : float option;
  output_tokens : float option;
  non_cached_input_tokens : float option;
  cache_read_input_tokens : float option;
  cache_write_input_tokens : float option;
  reasoning_tokens : float option;
  web_searches : float option;
  input_characters : float option;
  (* (modality, side) -> meter object fields *)
  media : (string * string * (string * float) list) list;
}

let empty_cost_usage =
  {
    input_tokens = None;
    output_tokens = None;
    non_cached_input_tokens = None;
    cache_read_input_tokens = None;
    cache_write_input_tokens = None;
    reasoning_tokens = None;
    web_searches = None;
    input_characters = None;
    media = [];
  }

let json_field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let json_number = function
  | Some (Json.Number raw) -> float_of_string_opt raw
  | _ -> None

let rec merge_json base patch =
  match (base, patch) with
  | Json.Object left, Json.Object right ->
      let keys =
        List.map fst left
        @ List.filter_map
            (fun (key, _) ->
              if List.mem_assoc key left then None else Some key)
            right
      in
      Json.Object
        (List.map
           (fun key ->
             let before = List.assoc_opt key left in
             let after = List.assoc_opt key right in
             let value =
               match (key, before, after) with
               | "when", Some b, _ -> b
               | _, Some b, None -> b
               | _, None, Some a -> a
               | _, Some (Json.Object _ as b), Some (Json.Object _ as a) ->
                   merge_json b a
               | _, _, Some a -> a
               | _ -> Json.Null
             in
             (key, value))
           keys)
  | _, patch -> patch

let rec cost_matches when_json facts =
  let fields = match when_json with Json.Object f -> f | _ -> [] in
  let all = List.assoc_opt "all" fields in
  let any = List.assoc_opt "any" fields in
  let not_ = List.assoc_opt "not" fields in
  let conditions =
    List.filter
      (fun (key, _) -> not (List.mem key [ "all"; "any"; "not" ]))
      fields
  in
  let results = ref [] in
  (match all with
   | Some (Json.Array items) ->
       results := List.map (fun item -> cost_matches item facts) items @ !results
   | _ -> ());
  (match any with
   | Some (Json.Array items) ->
       let mapped = List.map (fun item -> cost_matches item facts) items in
       results :=
         (if List.mem None mapped then None
          else Some (List.mem (Some true) mapped))
         :: !results
   | _ -> ());
  (match not_ with
   | Some item ->
       results :=
         (match cost_matches item facts with
          | None -> None
          | Some value -> Some (not value))
         :: !results
   | None -> ());
  List.iter
    (fun (key, condition) ->
      match List.assoc_opt key facts with
      | None -> results := None :: !results
      | Some fact ->
          let holds =
            let order value =
              match (fact, value) with
              | Fact_number a, Json.Number raw ->
                  Option.map (fun b -> a -. b) (float_of_string_opt raw)
              | Fact_string a, Json.String b -> Some (compare a b |> float_of_int)
              | _ -> None
            in
            let equals = json_field "equals" condition in
            let in_ = json_field "in" condition in
            let fact_json =
              match fact with
              | Fact_string s -> Json.String s
              | Fact_number n -> Json.Number (string_of_float n)
              | Fact_bool b -> Json.Bool b
            in
            match (equals, in_) with
            | Some value, _ -> Json.equal fact_json value
            | _, Some (Json.Array values) ->
                List.exists (Json.equal fact_json) values
            | _ -> (
                let check name pred =
                  match json_field name condition with
                  | Some value -> (
                      match order value with
                      | Some diff -> pred diff
                      | None -> false)
                  | None -> false
                in
                check "gt" (fun d -> d > 0.)
                || check "gte" (fun d -> d >= 0.)
                || check "lt" (fun d -> d < 0.)
                || check "lte" (fun d -> d <= 0.))
          in
          results := Some holds :: !results)
    conditions;
  if List.mem None !results then None
  else Some (List.for_all (fun r -> r = Some true) !results)

let cost_override prices facts =
  match json_field "overrides" prices with
  | Some (Json.Array items) ->
      List.fold_left
        (fun merged item ->
          match json_field "when" item with
          | Some when_json when cost_matches when_json facts = Some true ->
              merge_json merged item
          | _ -> merged)
        prices items
  | _ -> prices

let cost_factor_at factor path =
  let rec go node = function
    | [] -> node
    | key :: rest -> (
        match node with
        | Some (Json.Number _) -> node
        | Some (Json.Object fields) -> go (List.assoc_opt key fields) rest
        | _ -> None)
  in
  match go (Some factor) path with
  | None -> 1.
  | Some (Json.Number raw) -> Option.value (float_of_string_opt raw) ~default:1.
  | Some (Json.Object ((_, Json.Number raw) :: _)) ->
      Option.value (float_of_string_opt raw) ~default:1.
  | Some _ -> 1.

let estimate_cost cost usage facts =
  let multipliers =
    match json_field "multipliers" cost with
    | Some (Json.Array rules) ->
        List.filter
          (fun rule ->
            match json_field "when" rule with
            | Some when_json -> cost_matches when_json facts = Some true
            | None -> false)
          rules
    | _ -> []
  in
  let factor path =
    List.fold_left
      (fun product rule ->
        product
        *. cost_factor_at
             (Option.value (json_field "factor" rule) ~default:Json.Null)
             path)
      1. multipliers
  in
  let quantity_of modality side unit =
    if modality = "text" then
      if unit = "character" && side = "input" then
        Option.value usage.input_characters ~default:0.
      else 0.
    else
      let meter =
        List.find_map
          (fun (m, s, fields) ->
            if m = modality && s = side then Some fields else None)
          usage.media
      in
      let field name =
        Option.bind meter (fun fields -> List.assoc_opt name fields)
        |> Option.value ~default:0.
      in
      match unit with
      | "token" -> field "tokens"
      | "image" -> field "images"
      | "megapixel" -> field "megapixels"
      | "second" -> field "seconds"
      | "minute" -> field "seconds" /. 60.
      | _ -> 0.
  in
  let price modality side priced_elsewhere =
    let source =
      Option.bind (json_field modality cost) (json_field side)
    in
    match source with
    | None -> (side, "token", 0., 0.)
    | Some source ->
        let unit =
          match json_field "unit" source with
          | Some (Json.String unit) -> unit
          | _ -> "token"
        in
        let prices = cost_override source facts in
        let per_unit =
          if unit = "token" || unit = "character" then 1_000_000. else 1.
        in
        let at amount value path =
          amount *. Option.value value ~default:0.
          *. factor (modality :: side :: path)
          /. per_unit
        in
        let base_price = json_number (json_field "price" prices) in
        if modality <> "text" || unit <> "token" then
          let quantity = quantity_of modality side unit in
          (side, unit, quantity, at quantity base_price [ "price" ])
        else if side = "output" then
          let reasoning = Option.value usage.reasoning_tokens ~default:0. in
          let visible =
            max 0.
              (Option.value usage.output_tokens ~default:0. -. reasoning
              -. priced_elsewhere)
          in
          let reasoning_price =
            json_number (json_field "reasoning" prices)
          in
          let usd =
            at visible base_price [ "price" ]
            +. at reasoning
                 (match reasoning_price with
                  | Some _ -> reasoning_price
                  | None -> base_price)
                 (if reasoning_price = None then [ "price" ]
                  else [ "reasoning" ])
          in
          (side, unit, visible +. reasoning, usd)
        else
          let cache = json_field "cache" prices in
          let cache_field name =
            Option.bind cache (json_field name)
          in
          let explicit_field name =
            Option.bind (cache_field "explicit") (json_field name)
          in
          let read = Option.value usage.cache_read_input_tokens ~default:0. in
          let write =
            Option.value usage.cache_write_input_tokens ~default:0.
          in
          let fresh =
            max 0.
              ((match usage.non_cached_input_tokens with
                | Some value -> value
                | None ->
                    Option.value usage.input_tokens ~default:0. -. read
                    -. write)
              -. priced_elsewhere)
          in
          let write_price_json =
            match cache_field "write" with
            | Some _ as value -> value
            | None -> explicit_field "write"
          in
          let ttl =
            match List.assoc_opt "cacheTTL" facts with
            | Some (Fact_string ttl) -> Some ttl
            | _ -> None
          in
          let matched_ttl =
            match (write_price_json, ttl) with
            | Some (Json.Object fields), Some ttl ->
                List.mem_assoc ttl fields
            | _ -> false
          in
          let write_price =
            match write_price_json with
            | Some (Json.Object fields) ->
                if matched_ttl then
                  json_number (List.assoc_opt (Option.get ttl) fields)
                else
                  (match fields with
                   | (_, first) :: _ -> json_number (Some first)
                   | [] -> None)
            | Some _ as value -> (
                match json_number value with
                | Some _ as number -> number
                | None -> base_price)
            | None -> base_price
          in
          let read_price =
            match json_number (cache_field "read") with
            | Some _ as value -> value
            | None -> (
                match json_number (explicit_field "read") with
                | Some _ as value -> value
                | None -> base_price)
          in
          let usd =
            at fresh base_price [ "price" ]
            +. at read read_price [ "cache"; "read" ]
            +. at write write_price
                 (if matched_ttl then [ "cache"; "write"; Option.get ttl ]
                  else [ "cache"; "write" ])
          in
          (side, unit, fresh +. read +. write, usd)
  in
  let media =
    List.concat_map
      (fun modality ->
        List.map (fun side -> price modality side 0.) [ "input"; "output" ])
      [ "image"; "audio"; "video" ]
  in
  let tokens side =
    List.fold_left
      (fun sum (item_side, unit, quantity, _) ->
        if item_side = side && unit = "token" then sum +. quantity else sum)
      0. media
  in
  let text =
    List.map (fun side -> price "text" side (tokens side)) [ "input"; "output" ]
  in
  let search_price =
    match json_field "webSearch" cost with
    | Some search ->
        json_number (json_field "price" (cost_override search facts))
    | None -> None
  in
  List.fold_left (fun sum (_, _, _, usd) -> sum +. usd) 0. (text @ media)
  +. (Option.value usage.web_searches ~default:0.
      *. Option.value search_price ~default:0.
      *. factor [ "webSearch"; "price" ]
      /. 1000.)

let cost_facts ~usage ~body ~date ~utc_days ~utc_hours ?cache_ttl () =
  let tier =
    match json_field "service_tier" body with
    | Some (Json.String tier) -> Some tier
    | _ -> (
        match json_field "speed" body with
        | Some (Json.String "fast") -> Some "fast"
        | _ -> None)
  in
  let context =
    match usage.Turn.contextTokens with
    | Some _ as value -> value
    | None -> usage.Turn.inputTokens
  in
  List.filter_map Fun.id
    [
      Option.map (fun n -> ("context", Fact_number n)) context;
      Option.map (fun s -> ("serviceTier", Fact_string s)) tier;
      Option.map (fun s -> ("cacheTTL", Fact_string s)) cache_ttl;
      Some ("batch", Fact_bool false);
      Some ("date", Fact_string date);
      Some ("utcDays", Fact_string utc_days);
      Some ("utcHours", Fact_string utc_hours);
    ]

(* --- Endpoint (route/endpoint.ts) --- *)

let trim_base_url value =
  let len = ref (String.length value) in
  while !len > 0 && value.[!len - 1] = '/' do
    decr len
  done;
  String.sub value 0 !len

let encode_uri_component value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || String.contains "-_.!~*'()" c
      then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buf

let valid_url value =
  match String.index_opt value ':' with
  | Some colon when colon > 0 ->
      let scheme = String.sub value 0 colon in
      let rest =
        String.sub value (colon + 1) (String.length value - colon - 1)
      in
      String.for_all
        (fun c ->
          (c >= 'a' && c <= 'z')
          || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9')
          || String.contains "+-." c)
        scheme
      && String.length rest > 2
      && String.sub rest 0 2 = "//"
      && (let host = String.sub rest 2 (String.length rest - 2) in
          host <> "" && host.[0] <> '/' && not (String.contains host ' '))
  | _ -> false

let apply_query url query =
  if query = [] then url
  else
    let base, existing =
      match String.index_opt url '?' with
      | Some i ->
          ( String.sub url 0 i,
            String.sub url (i + 1) (String.length url - i - 1)
            |> String.split_on_char '&'
            |> List.filter (fun part -> part <> "")
            |> List.map (fun part ->
                   match String.index_opt part '=' with
                   | Some eq ->
                       ( String.sub part 0 eq,
                         String.sub part (eq + 1)
                           (String.length part - eq - 1) )
                   | None -> (part, "")) )
      | None -> (url, [])
    in
    let params = ref existing in
    List.iter
      (fun (key, values) ->
        let encoded_key = encode_uri_component key in
        let first_index =
          let rec find i = function
            | [] -> None
            | (k, _) :: _ when k = encoded_key -> Some i
            | _ :: rest -> find (i + 1) rest
          in
          find 0 !params
        in
        let kept =
          List.filter (fun (k, _) -> k <> encoded_key) !params
        in
        let additions =
          List.map
            (fun value -> (encoded_key, encode_uri_component value))
            values
        in
        params :=
          match first_index with
          | None -> kept @ additions
          | Some index ->
              let rec insert i = function
                | [] -> additions
                | items when i = index -> additions @ items
                | item :: rest -> item :: insert (i + 1) rest
              in
              insert 0 kept)
      query;
    base ^ "?"
    ^ String.concat "&"
        (List.map (fun (k, v) -> k ^ "=" ^ v) !params)

let endpoint_render ?base_url ~path ?(query = []) () =
  let url = trim_base_url (Option.value base_url ~default:"") ^ path in
  if valid_url url then Ok (apply_query url query)
  else Error ("InvalidRequest: Invalid request URL: " ^ url)

(* --- tool history normalization (tool-history.ts) --- *)

type history_tool_result = {
  id : string;
  name : string;
  namespace : string option;
  provider_executed : bool;
  result : Json.t;
}

type history_part =
  | History_text of string
  | History_tool_call of {
      id : string;
      name : string;
      namespace : string option;
      provider_executed : bool;
    }
  | History_tool_result of history_tool_result
  | History_file of Json.t

type history_message = { role : string; content : history_part list }

let normalize_tool_history messages =
  let normalized = ref [] in
  let pending = ref [] in
  let held = ref [] in
  let release_held () =
    if !pending = [] then begin
      normalized := !normalized @ !held;
      held := []
    end
  in
  let append_missing () =
    if !pending <> [] then
      normalized :=
        !normalized
        @ [
            {
              role = "tool";
              content =
                List.map
                  (fun (id, name, namespace) ->
                    History_tool_result
                      {
                        id;
                        name;
                        namespace;
                        provider_executed = false;
                        result =
                          tool_result_value ~result_type:"error"
                            (Json.String "Tool result missing");
                      })
                  !pending;
            };
          ];
    pending := [];
    release_held ()
  in
  let normalize_result part =
    match part with
    | History_tool_result r when not r.provider_executed ->
        let call =
          List.find_opt (fun (id, _, _) -> id = r.id) !pending
        in
        (match call with
         | Some _ ->
             pending :=
               List.filter (fun (id, _, _) -> id <> r.id) !pending
         | None -> ());
        let named =
          match call with
          | Some (_, name, namespace)
            when r.name <> name || r.namespace <> namespace ->
              { r with name; namespace }
          | _ -> r
        in
        let result =
          match named.result with
          | Json.Object fields -> (
              match
                ( List.assoc_opt "type" fields,
                  List.assoc_opt "value" fields )
              with
              | Some (Json.String "text"), Some (Json.String "") ->
                  tool_result_value ~result_type:"text"
                    (Json.String "(no tool output)")
              | Some (Json.String "error"), Some (Json.String "") ->
                  tool_result_value ~result_type:"error"
                    (Json.String "(no tool output)")
              | Some (Json.String "json"), None ->
                  tool_result_value ~result_type:"text"
                    (Json.String "(no tool output)")
              | Some (Json.String "content"), Some (Json.Array items) ->
                  let kept =
                    List.filter
                      (function
                        | Json.Object part ->
                            not
                              (List.assoc_opt "type" part
                               = Some (Json.String "text")
                              && List.assoc_opt "text" part
                                 = Some (Json.String ""))
                        | _ -> true)
                      items
                  in
                  if kept = [] then
                    tool_result_value ~result_type:"text"
                      (Json.String "(no tool output)")
                  else if List.length kept = List.length items then
                    named.result
                  else
                    tool_result_value ~result_type:"content"
                      (Json.Array kept)
              | _ -> named.result)
          | _ -> named.result
        in
        History_tool_result { named with result }
    | part -> part
  in
  List.iter
    (fun message ->
      if message.role = "user" || message.role = "assistant" then
        append_missing ();
      if message.role = "tool" then begin
        let content = List.map normalize_result message.content in
        if content <> [] then
          normalized := !normalized @ [ { message with content } ];
        release_held ()
      end
      else if message.role = "system" && !pending <> [] then
        held := !held @ [ message ]
      else begin
        normalized := !normalized @ [ message ];
        if message.role = "assistant" then
          List.iter
            (function
              | History_tool_call call when not call.provider_executed ->
                  pending :=
                    List.filter (fun (id, _, _) -> id <> call.id) !pending
                    @ [ (call.id, call.name, call.namespace) ]
              | _ -> ())
            message.content
      end)
    messages;
  append_missing ();
  !normalized

(* --- ResponseFold (schema/events.ts) ---
   Distinct from Turn.fold, which is the core session fold and keeps
   streaming tool entries; the ai fold only appends a tool call once
   the completed tool-call event arrives. *)

type fold_tool_call = {
  id : string;
  name : string;
  namespace : string option;
  input : Message.json;
  provider_executed : bool option;
  native : Turn.native;
}

type fold_tool_result = {
  id : string;
  name : string;
  namespace : string option;
  result : Message.json;
  provider_executed : bool option;
  native : Turn.native;
}

type fold_content =
  | Fold_text of { text : string; native : Turn.native }
  | Fold_reasoning of { text : string; native : Turn.native }
  | Fold_tool_call of fold_tool_call
  | Fold_tool_result of fold_tool_result
  | Fold_compaction of {
      provider : string;
      id : string option;
      representation : Turn.compaction_representation;
    }

type fold_slot = {
  kind : [ `Text | `Reasoning ];
  mutable chunks : string list;
  mutable final : string option;
  mutable native : Turn.native;
}

type fold_entry = Fold_slot of fold_slot | Fold_content of fold_content

type fold_state = {
  mutable entries : fold_entry list;
  text_slots : (string, fold_slot) Hashtbl.t;
  reasoning_slots : (string, fold_slot) Hashtbl.t;
  mutable invalid : (string * string * string) list;
  mutable usage : Turn.usage option;
  mutable finish : Turn.finish_details option;
  mutable events : Turn.event list;
}

let fold_empty () =
  {
    entries = [];
    text_slots = Hashtbl.create 4;
    reasoning_slots = Hashtbl.create 4;
    invalid = [];
    usage = None;
    finish = None;
    events = [];
  }

let fold_ensure_slot state kind id native =
  let table =
    match kind with
    | `Text -> state.text_slots
    | `Reasoning -> state.reasoning_slots
  in
  match Hashtbl.find_opt table id with
  | Some slot -> slot
  | None ->
      let slot = { kind; chunks = []; final = Some ""; native } in
      state.entries <- state.entries @ [ Fold_slot slot ];
      Hashtbl.replace table id slot;
      slot

let fold_delta state kind id text native =
  let slot = fold_ensure_slot state kind id native in
  if text <> "" then begin
    (match slot.final with
     | Some existing when existing <> "" ->
         slot.chunks <- existing :: slot.chunks;
         slot.final <- None
     | Some _ -> slot.final <- None
     | None -> ());
    slot.chunks <- text :: slot.chunks
  end;
  if native <> None then slot.native <- native

let fold_end state kind id text native =
  let table =
    match kind with
    | `Text -> state.text_slots
    | `Reasoning -> state.reasoning_slots
  in
  let slot =
    match text with
    | Some _ -> Some (fold_ensure_slot state kind id native)
    | None -> Hashtbl.find_opt table id
  in
  match slot with
  | None -> ()
  | Some slot ->
      (match text with
       | Some final ->
           slot.chunks <- [];
           slot.final <- Some final
       | None -> ());
      if native <> None then slot.native <- native

let fold_slot_text slot =
  match slot.final with
  | Some text -> text
  | None -> String.concat "" (List.rev slot.chunks)

let fold_reduce state event =
  state.events <- event :: state.events;
  (match event with
   | Turn.Text_start { id; native } ->
       ignore (fold_ensure_slot state `Text id native)
   | Turn.Text_delta { id; text; native } ->
       fold_delta state `Text id text native
   | Turn.Text_end { id; text; native } ->
       fold_end state `Text id text native
   | Turn.Reasoning_start { id; native } ->
       ignore (fold_ensure_slot state `Reasoning id native)
   | Turn.Reasoning_delta { id; text; native } ->
       fold_delta state `Reasoning id text native
   | Turn.Reasoning_end { id; text; native } ->
       fold_end state `Reasoning id text native
   | Turn.Tool_input_error { id; name; raw; _ } ->
       state.invalid <- state.invalid @ [ (id, name, raw) ]
   | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
       state.entries <-
         state.entries
         @ [
             Fold_content
               (Fold_tool_call
                  {
                    id;
                    name;
                    namespace;
                    input;
                    provider_executed = providerExecuted;
                    native;
                  });
           ]
   | Turn.Tool_result { id; name; namespace; result; providerExecuted; native; _ }
     ->
       state.entries <-
         state.entries
         @ [
             Fold_content
               (Fold_tool_result
                  {
                    id;
                    name;
                    namespace;
                    result;
                    provider_executed = providerExecuted;
                    native;
                  });
           ]
   | Turn.Step_finish { usage; _ } ->
       if usage <> None then state.usage <- usage
   | Turn.Finish { finish; usage; _ } ->
       if usage <> None then state.usage <- usage;
       state.finish <- Some finish
   | Turn.Compaction { provider; id; representation } ->
       state.entries <-
         state.entries
         @ [ Fold_content (Fold_compaction { provider; id; representation }) ]
   | Turn.Step_start _ | Turn.Tool_input_start _ | Turn.Tool_input_delta _
   | Turn.Tool_input_end _ | Turn.Tool_progress _ | Turn.Raw _ ->
       ());
  state

let fold_content state =
  List.map
    (function
      | Fold_slot slot -> (
          match slot.kind with
          | `Text -> Fold_text { text = fold_slot_text slot; native = slot.native }
          | `Reasoning ->
              Fold_reasoning
                { text = fold_slot_text slot; native = slot.native })
      | Fold_content content -> content)
    state.entries

let fold_text state =
  fold_content state
  |> List.filter_map (function Fold_text t -> Some t.text | _ -> None)
  |> String.concat ""

let fold_reasoning state =
  fold_content state
  |> List.filter_map (function
       | Fold_reasoning r -> Some r.text
       | _ -> None)
  |> String.concat ""

let fold_tool_calls state =
  List.filter_map
    (function Fold_tool_call call -> Some call | _ -> None)
    (fold_content state)

type fold_response = {
  content : fold_content list;
  text : string;
  reasoning : string;
  finish : Turn.finish_details;
  usage : Turn.usage option;
  events : Turn.event list;
}

let fold_complete (state : fold_state) =
  match state.finish with
  | None -> None
  | Some finish ->
      Some
        {
          content = fold_content state;
          text = fold_text state;
          reasoning = fold_reasoning state;
          finish;
          usage = state.usage;
          events = List.rev state.events;
        }

let fold_partial state = fold_text state

(* --- Secret (secret.ts) + Auth (route/auth.ts) ---
   A credential that never prints itself; header composition with
   credential fallback. Env lookup is injected (ConfigProvider in
   the original); headers are (name, value) pairs, names compared
   case-insensitively like effect Headers. *)

module Secret = struct
  type t = string

  let make value = value
  let value secret = secret
  let to_string _ = "<redacted>"
  let to_json _ = Json.String "<redacted>"
  let is_placeholder secret = secret = "<redacted>"
end

module Auth = struct
  type missing = { source : string; message : string }

  type credential = { load : unit -> (Secret.t, missing) result }

  type definition = {
    apply :
      (string * string) list -> ((string * string) list, missing) result;
    with_key : (credential -> definition) option;
  }

  let missing source = { source; message = "Missing auth credential: " ^ source }

  let set_header headers name value =
    let lower = String.lowercase_ascii name in
    List.filter (fun (k, _) -> String.lowercase_ascii k <> lower) headers
    @ [ (lower, value) ]

  let remove_header headers name =
    let lower = String.lowercase_ascii name in
    List.filter (fun (k, _) -> String.lowercase_ascii k <> lower) headers

  let get_header headers name =
    List.assoc_opt (String.lowercase_ascii name)
      (List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers)

  let rec make_definition apply with_key =
    {
      apply;
      with_key;
    }

  and from_credential source render =
    make_definition
      (fun headers ->
        match source.load () with
        | Error e -> Error e
        | Ok secret ->
            Ok
              (List.fold_left
                 (fun hs (name, value) -> set_header hs name value)
                 headers (render (Secret.value secret))))
      None

  let credential_bearer cred =
    from_credential cred (fun secret -> [ ("authorization", "Bearer " ^ secret) ])

  let credential_header cred name =
    from_credential cred (fun secret -> [ (name, secret) ])

  let credential_or_else cred that =
    {
      load =
        (fun () ->
          match cred.load () with
          | Ok _ as ok -> ok
          | Error _ -> that.load ());
    }

  let secret_result key source =
    if Secret.value key = "" then Error (missing source)
    else if Secret.is_placeholder key then
      Error
        {
          source;
          message =
            "The API key is the \"<redacted>\" placeholder a printed key \
             leaves";
        }
    else Ok key

  let optional ?(source = "optional value") key =
    {
      load =
        (fun () ->
          match key with
          | None -> Error (missing source)
          | Some key -> secret_result key source);
    }

  let config ~env name =
    {
      load =
        (fun () ->
          match env name with
          | Some value when value <> "" -> Ok (Secret.make value)
          | _ -> Error { source = name; message = name ^ " is not set" });
    }

  let none = make_definition (fun headers -> Ok headers) None

  let remove name =
    make_definition (fun headers -> Ok (remove_header headers name)) None

  let custom apply = make_definition apply None

  let with_key definition override =
    make_definition definition.apply (Some override)

  let rec and_then definition that =
    let override =
      match that.with_key with
      | Some right_key ->
          Some (fun cred -> and_then (make_definition definition.apply None) (right_key cred))
      | None -> (
          match definition.with_key with
          | Some override -> Some (fun cred -> and_then (override cred) that)
          | None -> None)
    in
    make_definition
      (fun headers ->
        match definition.apply headers with
        | Error e -> Error e
        | Ok headers -> that.apply headers)
      override

  let or_else definition that =
    make_definition
      (fun headers ->
        match definition.apply headers with
        | Ok _ as ok -> ok
        | Error _ -> that.apply headers)
      (match definition.with_key with
       | Some _ as some -> some
       | None -> that.with_key)

  let bearer_of_credential = credential_bearer
  let bearer key = credential_bearer (optional ~source:"value" (Some key))
  let header name key = credential_header (optional ~source:"value" (Some key)) name

  type api_key = {
    env : string list;
    header : string;
    prefix : string;
    auth_token : bool option;
  }

  let api_key ?header ?prefix ?auth_token env =
    let header = Option.value header ~default:"authorization" in
    {
      env;
      header;
      prefix =
        (match prefix with
         | Some prefix -> prefix
         | None ->
             if String.lowercase_ascii header = "authorization" then "Bearer "
             else "");
      auth_token;
    }

  let api_key_credential ~env key names =
    List.fold_left
      (fun loaded name -> credential_or_else loaded (config ~env name))
      (optional ~source:"apiKey" key)
      names

  let from_api_key format cred =
    from_credential cred (fun secret ->
        [ (format.header, format.prefix ^ secret) ])

  (* key: None = caller gave no key, Some None = apiKey:false,
     Some (Some k) = explicit key. *)
  let from_authentication ~env format key =
    let render cred = from_api_key format cred in
    match key with
    | Some None -> with_key none render
    | Some (Some k) ->
        with_key (render (api_key_credential ~env (Some k) format.env)) render
    | None ->
        with_key (render (api_key_credential ~env None format.env)) render

  (* toAIError: Authentication reason carrying the message. *)
  let to_ai_error (e : missing) = ("Authentication", e.message)
end

(* --- Media (media.ts + utils/media-type.ts) --- *)

module Media = struct
  type source =
    | Bytes of { data : string; media_type : string }
    | Base64 of { data : string; media_type : string }
    | Url of { url : string; media_type : string option; expires_at : float option }
    | Ref of { provider : string; id : string; media_type : string option }

  type asset = { source : source; media_type : string }

  exception Invalid of string

  let invalid message = raise (Invalid message)

  let starts_with bytes prefix =
    let n = String.length prefix in
    String.length bytes >= n && String.sub bytes 0 n = prefix

  let ascii bytes start len =
    if String.length bytes >= start + len then Some (String.sub bytes start len)
    else None

  (* ai/src/utils/media-type.ts, shared with core Mime. *)
  let detect_media_type bytes = Mime.detect_media_type bytes

  let file_media_type bytes path = Mime.file_media_type bytes path

  let media_type_extension media_type = Mime.media_type_extension media_type

  let kind_of media_type =
    let lower = String.lowercase_ascii media_type in
    let has prefix = starts_with lower prefix in
    if has "image/" then "image"
    else if has "video/" then "video"
    else if has "audio/" then "audio"
    else if lower = "application/pdf" || has "text/" then "document"
    else "other"

  let octet_stream = "application/octet-stream"

  let of_source source =
    let declared =
      match source with
      | Bytes r -> Some r.media_type
      | Base64 r -> Some r.media_type
      | Url r -> r.media_type
      | Ref r -> r.media_type
    in
    let media_type =
      match declared with
      | Some t -> t
      | None -> (
          match source with
          | Bytes r ->
              Option.value (detect_media_type r.data) ~default:octet_stream
          | _ -> octet_stream)
    in
    { source; media_type }

  let bytes ?media_type data =
    of_source
      (Bytes
         {
           data;
           media_type =
             (match media_type with
              | Some t -> t
              | None ->
                  Option.value (detect_media_type data) ~default:octet_stream);
         })

  let base64 data media_type = of_source (Base64 { data; media_type })

  let url ?media_type ?expires_at value =
    of_source (Url { url = value; media_type; expires_at })

  let ref_ ?media_type provider id =
    of_source (Ref { provider; id; media_type })

  (* data:<mime>(;params)*;base64,<data>, scheme case-insensitive *)
  let parse_data_url value =
    let n = String.length value in
    if n < 5 || String.lowercase_ascii (String.sub value 0 5) <> "data:" then
      None
    else
      match String.index_opt value ',' with
      | None -> None
      | Some comma ->
          let header = String.sub value 5 (comma - 5) in
          let parts = String.split_on_char ';' header in
          (match parts with
           | mime :: params
             when mime <> ""
                  && List.exists
                       (fun p -> String.lowercase_ascii p = "base64")
                       params
                  && List.for_all (fun p -> p <> "") (mime :: params) ->
               Some
                 (base64
                    (String.sub value (comma + 1) (n - comma - 1))
                    mime)
           | _ -> None)

  let from_data_url value =
    match parse_data_url value with
    | Some asset -> asset
    | None -> invalid "Media data URLs must contain a MIME type and base64 data"

  let from_tool_file ~uri ~mime =
    match parse_data_url uri with
    | Some asset -> (
        match asset.source with
        | Base64 r -> base64 r.data mime
        | _ -> asset)
    | None ->
        let contains_scheme =
          let rec go i =
            i + 3 <= String.length uri
            && (String.sub uri i 3 = "://" || go (i + 1))
          in
          go 0
        in
        if contains_scheme then url ~media_type:mime uri else base64 uri mime

  let is_base64 value =
    let n = String.length value in
    let rec go i padding =
      if i >= n then true
      else
        let c = value.[i] in
        if c = '=' then padding < 2 && go (i + 1) (padding + 1)
        else if padding > 0 then
          (* only whitespace may follow padding *)
          (c = ' ' || c = '\t' || c = '\n' || c = '\r') && go (i + 1) padding
        else if
          (c >= 'A' && c <= 'Z')
          || (c >= 'a' && c <= 'z')
          || (c >= '0' && c <= '9')
          || c = '+' || c = '/' || c = '-' || c = '_'
          || c = ' ' || c = '\t' || c = '\n' || c = '\r'
        then go (i + 1) padding
        else false
    in
    go 0 0

  let base64_decode_head value =
    (* decode at most the first 64 chars, like sniffBase64 *)
    let head = String.sub value 0 (min 64 (String.length value)) in
    let value_of c =
      if c >= 'A' && c <= 'Z' then Char.code c - Char.code 'A'
      else if c >= 'a' && c <= 'z' then Char.code c - Char.code 'a' + 26
      else if c >= '0' && c <= '9' then Char.code c - Char.code '0' + 52
      else if c = '+' || c = '-' then 62
      else if c = '/' || c = '_' then 63
      else -1
    in
    let chars =
      List.filter_map
        (fun c ->
          if c = '=' || c = ' ' || c = '\t' || c = '\n' || c = '\r' then None
          else
            let v = value_of c in
            if v < 0 then None else Some v)
        (List.init (String.length head) (String.get head))
    in
    let buf = Buffer.create 48 in
    let rec go = function
      | a :: b :: c :: d :: rest ->
          let n = (a lsl 18) lor (b lsl 12) lor (c lsl 6) lor d in
          Buffer.add_char buf (Char.chr ((n lsr 16) land 0xff));
          Buffer.add_char buf (Char.chr ((n lsr 8) land 0xff));
          Buffer.add_char buf (Char.chr (n land 0xff));
          go rest
      | [ a; b; c ] ->
          let n = (a lsl 18) lor (b lsl 12) lor (c lsl 6) in
          Buffer.add_char buf (Char.chr ((n lsr 16) land 0xff));
          Buffer.add_char buf (Char.chr ((n lsr 8) land 0xff))
      | [ a; b ] ->
          let n = (a lsl 18) lor (b lsl 12) in
          Buffer.add_char buf (Char.chr ((n lsr 16) land 0xff))
      | _ -> ()
    in
    go chars;
    Buffer.contents buf

  let require_media_type detected =
    match detected with
    | Some t -> t
    | None ->
        invalid "Media data needs a mediaType because its type cannot be detected"

  type input = Asset of asset | Bytes_input of string | Url_input of string | String_input of string

  let make ?media_type input =
    match input with
    | Asset asset -> asset
    | Bytes_input data ->
        bytes
          ~media_type:
            (match media_type with
             | Some t -> t
             | None -> require_media_type (detect_media_type data))
          data
    | Url_input value -> (
        if String.length value >= 5
           && String.lowercase_ascii (String.sub value 0 5) = "data:"
        then
          match parse_data_url value with
          | Some asset -> (
              match (asset.source, media_type) with
              | Base64 r, Some t -> base64 r.data t
              | _ -> asset)
          | None ->
              invalid "Media data URLs must contain a MIME type and base64 data"
        else url ?media_type value)
    | String_input value ->
        if String.length value >= 5
           && String.lowercase_ascii (String.sub value 0 5) = "data:"
        then
          match parse_data_url value with
          | Some asset -> (
              match (asset.source, media_type) with
              | Base64 r, Some t -> base64 r.data t
              | _ -> asset)
          | None ->
              invalid "Media data URLs must contain a MIME type and base64 data"
        else if
          let lower = String.lowercase_ascii value in
          starts_with lower "http://" || starts_with lower "https://"
        then url ?media_type value
        else if not (is_base64 value) then
          invalid
            "Media strings must be base64, a data URL or an http(s) URL; \
             read files with ai.file"
        else
          base64 value
            (match media_type with
             | Some t -> t
             | None ->
                 require_media_type
                   (detect_media_type (base64_decode_head value)))

  let is_image_asset asset =
    kind_of asset.media_type = "image"
    ||
    match asset.source with
    | Url r -> r.media_type = None
    | Ref r -> r.media_type = None
    | _ -> false

  let image ?media_type input =
    let asset = make ?media_type input in
    if not (is_image_asset asset) then
      invalid (Printf.sprintf "expected an image, got %s" asset.media_type);
    asset

  let base64_encode data =
    let alphabet =
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    in
    let n = String.length data in
    let buf = Buffer.create ((n + 2) / 3 * 4) in
    let rec go i =
      if i < n then begin
        let a = Char.code data.[i] in
        let b = if i + 1 < n then Char.code data.[i + 1] else 0 in
        let c = if i + 2 < n then Char.code data.[i + 2] else 0 in
        Buffer.add_char buf alphabet.[a lsr 2];
        Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
        Buffer.add_char buf
          (if i + 1 < n then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
           else '=');
        Buffer.add_char buf (if i + 2 < n then alphabet.[c land 63] else '=');
        go (i + 3)
      end
    in
    go 0;
    Buffer.contents buf

  let inline asset =
    match asset.source with
    | Bytes r ->
        let media_type = String.lowercase_ascii asset.media_type in
        let encoded = base64_encode r.data in
        Some
          ( media_type,
            encoded,
            Printf.sprintf "data:%s;base64,%s" media_type encoded )
    | Base64 r ->
        let media_type = String.lowercase_ascii asset.media_type in
        Some
          ( media_type,
            r.data,
            Printf.sprintf "data:%s;base64,%s" media_type r.data )
    | Url _ | Ref _ -> None

  (* media.test.ts: source round-trip through Media.from(asset.source)
     and AssetSchema encoding. Transient url download headers never
     enter the JSON form. *)
  let source_to_json = function
    | Bytes r ->
        Json.Object
          [
            ("type", Json.String "bytes");
            ("data", Json.String (base64_encode r.data));
            ("mediaType", Json.String r.media_type);
          ]
    | Base64 r ->
        Json.Object
          [
            ("type", Json.String "base64");
            ("data", Json.String r.data);
            ("mediaType", Json.String r.media_type);
          ]
    | Url r ->
        Json.Object
          ([
             ("type", Json.String "url");
             ("url", Json.String r.url);
           ]
          @ (match r.media_type with
             | Some t -> [ ("mediaType", Json.String t) ]
             | None -> [])
          @
          match r.expires_at with
          | Some e -> [ ("expiresAt", Json.Number (Printf.sprintf "%g" e)) ]
          | None -> [])
    | Ref r ->
        Json.Object
          ([
             ("type", Json.String "ref");
             ("provider", Json.String r.provider);
             ("id", Json.String r.id);
           ]
          @
          match r.media_type with
          | Some t -> [ ("mediaType", Json.String t) ]
          | None -> [])

  let source_of_json json =
    let str k =
      match Json.find k json with Some (Json.String s) -> Some s | _ -> None
    in
    match str "type" with
    | Some "base64" -> (
        match (str "data", str "mediaType") with
        | Some data, Some media_type -> Some (Base64 { data; media_type })
        | _ -> None)
    | Some "bytes" -> (
        match (str "data", str "mediaType") with
        | Some data, Some media_type ->
            Some (Bytes { data = Mime.base64_decode data; media_type })
        | _ -> None)
    | Some "url" -> (
        match str "url" with
        | Some url ->
            Some
              (Url
                 {
                   url = String.trim url;
                   media_type = str "mediaType";
                   expires_at =
                     Option.bind (Json.find "expiresAt" json) Json.as_float;
                 })
        | None -> None)
    | Some "ref" -> (
        match (str "provider", str "id") with
        | Some provider, Some id ->
            Some (Ref { provider; id; media_type = str "mediaType" })
        | _ -> None)
    | _ -> None

  let asset_to_json ?info asset =
    Json.Object
      ([ ("source", source_to_json asset.source) ]
      @ match info with Some info -> [ ("info", info) ] | None -> [])

  let kind asset = kind_of asset.media_type

  let expires_at asset =
    match asset.source with Url r -> r.expires_at | _ -> None

  (* Local file references are request errors (construction and
     decoding still succeed); read files with ai.file(path). *)
  let local_file_rejection asset =
    let is_file_uri value =
      let lower = String.lowercase_ascii (String.trim value) in
      starts_with lower "file:"
    in
    match asset.source with
    | Url r when is_file_uri r.url ->
        Some "local files cannot be sent by reference; read them with ai.file(path)"
    | Ref r when is_file_uri r.id ->
        Some "local files cannot be sent by reference; read them with ai.file(path)"
    | _ -> None
end

(* Canonical message content parts routed by this replica
   (schema/messages.ts TextPart / MediaPart). *)
module Content_part = struct
  type t =
    | Text of string
    | Media of {
        asset : Media.asset;
        filename : string option;
        (* MediaPart.native: per-provider metadata records
           (schema/messages.ts), e.g. {openai:{detail:"low"}}. *)
        native : Message.json option;
      }
end

(* --- Cache policy (cache-policy.ts) ---
   Pure placement over a provider-neutral request shape: tools
   (with namespaces), system parts, messages of typed parts.
   Manual hints are preserved and count against the breakpoint
   budget (cap 4 unless the model declares otherwise). *)

module Cache_policy = struct
  type hint = { ttl : string option }

  type messages_strategy =
    | Latest_user_message
    | Latest_assistant
    | Tail of int

  type policy =
    | Auto
    | None_policy
    | Object of {
        tools : bool option;
        system : bool option;
        messages : messages_strategy option option;
        ttl : string option;
      }

  type explicit =
    | No_explicit
    | Explicit_all
    | Explicit_targets of {
        targets : string list;
        max_breakpoints : int option;
      }

  type part = { kind : string; cache : hint option }
  type message = { role : string; content : part list; marker : bool }

  type tool_entry =
    | Tool of { name : string; cache : hint option }
    | Namespace of { name : string; tools : tool_entry list }

  type request = {
    tools : tool_entry list;
    system : part list;
    messages : message list;
    cache : policy option;
    explicit : explicit;
  }

  let qwen = Explicit_targets { targets = [ "system"; "messages" ]; max_breakpoints = None }

  let gateway_cache model_id =
    let id =
      if String.length model_id > 0 && model_id.[0] = '~' then
        String.sub model_id 1 (String.length model_id - 1)
      else model_id
    in
    let has prefix =
      String.length id >= String.length prefix
      && String.sub id 0 (String.length prefix) = prefix
    in
    if has "anthropic/" then Explicit_all
    else if has "qwen/" || has "alibaba/qwen" then qwen
    else No_explicit

  let request_ttl (request : request) =
    match request.cache with
    | Some (Object o) -> o.ttl
    | _ -> None

  type resolved = {
    r_tools : bool;
    r_system : bool;
    r_messages : messages_strategy option;
  }

  let auto = { r_tools = true; r_system = true; r_messages = Some (Tail 1) }
  let none_resolved = { r_tools = false; r_system = false; r_messages = None }

  let resolve policy =
    match policy with
    | Some None_policy -> none_resolved
    | Some (Object o) ->
        {
          r_tools = Option.value o.tools ~default:auto.r_tools;
          r_system = Option.value o.system ~default:auto.r_system;
          r_messages =
            (match o.messages with
             | Some m -> m
             | None -> auto.r_messages);
        }
    | Some Auto | None -> auto

  let select_policy explicit policy =
    match explicit with
    | No_explicit -> none_resolved
    | Explicit_all -> resolve policy
    | Explicit_targets { targets; _ } ->
        let placed = resolve policy in
        {
          r_tools = List.mem "tools" targets && placed.r_tools;
          r_system = List.mem "system" targets && placed.r_system;
          r_messages =
            (if List.mem "messages" targets then placed.r_messages else None);
        }

  let places_markers (request : request) =
    let policy = select_policy request.explicit request.cache in
    policy.r_tools || policy.r_system || policy.r_messages <> None

  let is_cacheable part = part.kind <> "compaction" && part.kind <> "effort"

  let rec count_tool_hints tools =
    List.fold_left
      (fun count -> function
        | Tool t -> count + if t.cache = None then 0 else 1
        | Namespace ns -> count + count_tool_hints ns.tools)
      0 tools

  let count_hints (request : request) =
    count_tool_hints request.tools
    + List.fold_left
        (fun c (p : part) -> c + if p.cache = None then 0 else 1)
        0 request.system
    + List.fold_left
        (fun c m ->
          c
          + List.fold_left
              (fun c (p : part) ->
                c + if is_cacheable p && p.cache <> None then 1 else 0)
              0 m.content)
        0 request.messages

  let rec mark_last_tool tools hint budget =
    match List.rev tools with
    | [] -> tools
    | Namespace ns :: rest ->
        let nested = mark_last_tool ns.tools hint budget in
        if nested = ns.tools then tools
        else List.rev (Namespace { ns with tools = nested } :: rest)
    | Tool t :: rest ->
        if t.cache <> None || !budget = 0 then tools
        else begin
          budget := !budget - 1;
          List.rev (Tool { t with cache = Some hint } :: rest)
        end

  let mark_system (system : part list) hint budget =
    let n = List.length system in
    List.mapi
      (fun i (part : part) ->
        if (i <> 0 && i <> n - 1) || part.cache <> None || !budget = 0 then part
        else begin
          budget := !budget - 1;
          { part with cache = Some hint }
        end)
      system

  let mark_message_at (messages : message list) index hint budget =
    if index < 0 || index >= List.length messages then messages
    else
      let target = List.nth messages index in
      if target.content = [] then messages
      else
        let last_index_where pred =
          List.fold_left
            (fun acc (i, p) -> if pred p then i else acc)
            (-1)
            (List.mapi (fun i p -> (i, p)) target.content)
        in
        let last_text = last_index_where (fun p -> p.kind = "text") in
        let mark_at =
          if last_text >= 0 then last_text else last_index_where is_cacheable
        in
        if mark_at < 0 then messages
        else
          let existing = List.nth target.content mark_at in
          if
            (not (is_cacheable existing)) || existing.cache <> None
            || !budget = 0
          then messages
          else begin
            budget := !budget - 1;
            List.mapi
              (fun i (m : message) ->
                if i <> index then m
                else
                  {
                    m with
                    content =
                      List.mapi
                        (fun j (p : part) ->
                          if j = mark_at then { p with cache = Some hint }
                          else p)
                        m.content;
                  })
              messages
          end

  let last_index_of_role (messages : message list) role =
    List.fold_left
      (fun acc (i, m) -> if m.role = role then i else acc)
      (-1)
      (List.mapi (fun i m -> (i, m)) messages)

  let mark_messages (messages : message list) strategy hint budget =
    if messages = [] then messages
    else
      match strategy with
      | Latest_user_message ->
          mark_message_at messages (last_index_of_role messages "user") hint
            budget
      | Latest_assistant ->
          mark_message_at messages
            (last_index_of_role messages "assistant")
            hint budget
      | Tail tail ->
          let n = List.length messages in
          let start = ref n and remaining = ref tail in
          while !remaining > 0 && !start > 0 do
            start := !start - 1;
            if not (List.nth messages !start).marker then
              remaining := !remaining - 1
          done;
          List.fold_left
            (fun msgs (i, m) ->
              if i >= !start && not m.marker then
                mark_message_at msgs i hint budget
              else msgs)
            messages
            (List.mapi (fun i m -> (i, m)) messages)

  let apply (request : request) =
    let policy = select_policy request.explicit request.cache in
    if (not policy.r_tools) && (not policy.r_system)
       && policy.r_messages = None
    then request
    else
      let hint = { ttl = request_ttl request } in
      let cap =
        match request.explicit with
        | Explicit_targets { max_breakpoints = Some cap; _ } -> cap
        | _ -> 4
      in
      let budget = ref (max 0 (cap - count_hints request)) in
      let tools =
        if policy.r_tools then mark_last_tool request.tools hint budget
        else request.tools
      in
      let system =
        if policy.r_system then mark_system request.system hint budget
        else request.system
      in
      let messages =
        match policy.r_messages with
        | Some strategy -> mark_messages request.messages strategy hint budget
        | None -> request.messages
      in
      { request with tools; system; messages }

  (* Manual CacheHint placements, addressed by tool / system-part /
     (message, part) index in the provider's simplified request.
     [apply] preserves them and counts them against the cap; the
     per-protocol lowering then spends its own 4-breakpoint budget
     in protocol order (utils/cache.ts). *)
  type manual = {
    tool_hints : (int * hint) list;
    system_hints : (int * hint) list;
    message_hints : ((int * int) * hint) list;
  }

  let empty_manual = { tool_hints = []; system_hints = []; message_hints = [] }

  let with_manual (request : request) manual =
    let hint_at index hints = List.assoc_opt index hints in
    let rec mark_tools index = function
      | [] -> []
      | Tool t :: rest ->
          Tool
            {
              t with
              cache =
                (match hint_at index manual.tool_hints with
                 | Some _ as hint -> hint
                 | None -> t.cache);
            }
          :: mark_tools (index + 1) rest
      | Namespace ns :: rest ->
          Namespace { ns with tools = mark_tools index ns.tools }
          :: mark_tools (index + List.length ns.tools) rest
    in
    {
      request with
      tools = mark_tools 0 request.tools;
      system =
        List.mapi
          (fun index (part : part) ->
            match hint_at index manual.system_hints with
            | Some hint -> { part with cache = Some hint }
            | None -> part)
          request.system;
      messages =
        List.mapi
          (fun message_index (message : message) ->
            {
              message with
              content =
                List.mapi
                  (fun part_index (part : part) ->
                    match
                      List.assoc_opt (message_index, part_index)
                        manual.message_hints
                    with
                    | Some hint -> { part with cache = Some hint }
                    | None -> part)
                  message.content;
            })
          request.messages;
    }

  let manual_of_applied (request : request) : manual =
    let rec tool_hints index = function
      | [] -> []
      | Tool t :: rest ->
          (match t.cache with
           | Some hint -> [ (index, hint) ]
           | None -> [])
          @ tool_hints (index + 1) rest
      | Namespace ns :: rest ->
          tool_hints index ns.tools
          @ tool_hints (index + List.length ns.tools) rest
    in
    {
      tool_hints = tool_hints 0 request.tools;
      system_hints =
        List.filter_map
          (fun (index, (part : part)) ->
            Option.map (fun hint -> (index, hint)) part.cache)
          (List.mapi (fun index part -> (index, part)) request.system);
      message_hints =
        List.concat_map
          (fun (message_index, (message : message)) ->
            List.filter_map
              (fun (part_index, (part : part)) ->
                Option.map
                  (fun hint -> ((message_index, part_index), hint))
                  part.cache)
              (List.mapi (fun index part -> (index, part)) message.content))
          (List.mapi (fun index message -> (index, message)) request.messages);
    }

  (* utils/cache.ts Breakpoints: shared counter, dropped past cap. *)
  type breakpoints = { mutable remaining : int; mutable dropped : int }

  let max_breakpoints = 4
  let new_breakpoints ?(cap = max_breakpoints) () = { remaining = cap; dropped = 0 }

  let take breakpoints =
    if breakpoints.remaining <= 0 then begin
      breakpoints.dropped <- breakpoints.dropped + 1;
      false
    end
    else begin
      breakpoints.remaining <- breakpoints.remaining - 1;
      true
    end

  (* cacheControl(): {type:"ephemeral", ttl?} once a breakpoint is
     spent; undefined for no hint or an exhausted budget. *)
  let cache_control breakpoints = function
    | None -> None
    | Some hint ->
        if not (take breakpoints) then None
        else
          Some
            (Message.Object
               ([ ("type", Message.String "ephemeral") ]
               @
               match hint.ttl with
               | Some ttl -> [ ("ttl", Message.String ttl) ]
               | None -> []))

  let places_markers_for explicit policy =
    let placed = select_policy explicit policy in
    placed.r_tools || placed.r_system || placed.r_messages <> None

  (* openAIRequestTTL: request-level lifetime for routes that place
     no inline markers (openai-chat lowerOptions). *)
  let openai_ttl_fields explicit policy =
    if places_markers_for explicit policy then []
    else
      match policy with
      | Some (Object { ttl = Some "24h"; _ }) ->
          [ ("prompt_cache_retention", Message.String "24h") ]
      | Some (Object { ttl = Some ttl; _ }) ->
          [
            ( "prompt_cache_options",
              Message.Object [ ("ttl", Message.String ttl) ] );
          ]
      | _ -> []
end

(* --- AIError.partial (schema/finish.ts PartialResponse,
   schema/errors.ts withPartial; error-partial.test.ts) --- *)

type partial_response = { text : string }

type ai_error = { reason_tag : string; message : string; partial : partial_response option }

let with_partial error partial =
  match partial with
  | None -> error
  | Some partial -> { error with partial = Some partial }

(* What arrived before a mid-stream failure: the folded text, or
   nothing when no output arrived (error stays identical). *)
let partial_of_fold state =
  let text = fold_text state in
  if text = "" then None else Some { text }

let partial_to_json partial =
  Json.Object [ ("text", Json.String partial.text) ]

let partial_of_json = function
  | Json.Object fields -> (
      match List.assoc_opt "text" fields with
      | Some (Json.String text) -> Some { text }
      | _ -> None)
  | _ -> None

(* --- Extraction (experimental/extraction.ts +
   experimental/cloudflare-run-extraction.ts) ---
   Clairic typed extraction: request body shaping and per-field
   answer decoding. Transport stays with the caller; errors carry
   the original AIError reason tags. *)

module Extraction = struct
  type error = { tag : string; message : string }

  let invalid_output message = Error { tag = "InvalidOutput"; message }
  let invalid_request message = Error { tag = "InvalidRequest"; message }

  let route_name = "Cloudflare Run"
  let provider = "cloudflare-workers-ai"

  let answer_types =
    [ "text"; "number"; "date"; "time"; "datetime"; "duration"; "list";
      "estimate"; "forecast" ]

  let is_answer_type type_ = List.mem type_ answer_types

  (* Empty field map is rejected before the network. *)
  let validate_fields fields =
    if fields = [] then
      invalid_request "Extraction fields must not be empty"
    else Ok ()

  (* Body: native/http merge under model/state/fields; each field's
     nullThreshold is renamed to null_threshold, rest verbatim. *)
  let body ~model_id ~input ~fields ?reference_date ?(native = [])
      ?(http_body = []) () =
    let merged =
      List.fold_left
        (fun acc (k, v) -> (k, v) :: List.remove_assoc k acc)
        native http_body
      |> List.rev
    in
    let field_json field =
      match field with
      | Json.Object entries -> (
          match List.assoc_opt "nullThreshold" entries with
          | None -> field
          | Some threshold ->
              Json.Object
                (List.remove_assoc "nullThreshold" entries
                @ [ ("null_threshold", threshold) ]))
      | other -> other
    in
    let base =
      List.filter
        (fun (k, _) ->
          not (List.mem k [ "model"; "state"; "fields"; "reference_date" ]))
        merged
    in
    Json.Object
      (base
      @ [
          ("model", Json.String model_id);
          ("state", Json.String input);
          ( "fields",
            Json.Object
              (List.map (fun (name, field) -> (name, field_json field)) fields)
          );
        ]
      @
      match reference_date with
      | None -> []
      | Some date -> [ ("reference_date", Json.String date) ])

  let endpoint_path model_id = "/" ^ model_id

  let is_number = function Json.Number _ -> true | _ -> false
  let is_string = function Json.String _ -> true | _ -> false
  let is_span = function
    | Json.Array [ Json.Number _; Json.Number _ ] -> true
    | _ -> false

  let number_or_date v = is_number v || is_string v

  (* Decode one typed answer: keep only schema fields, rename wire
     keys (p_null/p_below/p_above), validate value shapes. Extra
     wire fields (type, calendar, ...) are dropped, as Schema.Struct
     decoding does. *)
  let decode_answer type_ answer =
    let fields =
      match answer with Json.Object f -> f | _ -> []
    in
    let get k = List.assoc_opt k fields in
    let opt_number out_key wire_key acc =
      match get wire_key with
      | None -> Ok acc
      | Some (Json.Number _ as v) -> Ok (acc @ [ (out_key, v) ])
      | Some _ -> Error ()
    in
    let ( let* ) = Result.bind in
    let value_answer value_ok =
      match get "value" with
      | None -> Error ()
      | Some value ->
          if value <> Json.Null && not (value_ok value) then Error ()
          else
            let* acc = Ok [ ("value", value) ] in
            let* acc =
              match get "guess" with
              | None -> Ok acc
              | Some guess ->
                  if value_ok guess then Ok (acc @ [ ("guess", guess) ])
                  else Error ()
            in
            let* acc = opt_number "nullProbability" "p_null" acc in
            let* acc = opt_number "confidence" "confidence" acc in
            let* acc =
              match get "span" with
              | None -> Ok acc
              | Some span ->
                  if is_span span then Ok (acc @ [ ("span", span) ])
                  else Error ()
            in
            Ok (Json.Object acc)
    in
    let estimate fields =
      let get k = List.assoc_opt k fields in
      match (get "value", get "median", get "p10", get "p90") with
      | Some value, Some median, Some p10, Some p90
        when number_or_date value && number_or_date median
             && number_or_date p10 && number_or_date p90 ->
          let acc = [ ("value", value) ] in
          let acc =
            match get "mean" with
            | Some mean when number_or_date mean -> acc @ [ ("mean", mean) ]
            | Some _ -> acc
            | None -> acc
          in
          let acc = acc @ [ ("median", median); ("p10", p10); ("p90", p90) ] in
          let* acc =
            match get "p_below" with
            | None -> Ok acc
            | Some (Json.Number _ as v) ->
                Ok (acc @ [ ("belowProbability", v) ])
            | Some _ -> Error ()
          in
          let* acc =
            match get "p_above" with
            | None -> Ok acc
            | Some (Json.Number _ as v) ->
                Ok (acc @ [ ("aboveProbability", v) ])
            | Some _ -> Error ()
          in
          let* acc =
            match get "quantiles" with
            | None -> Ok acc
            | Some (Json.Array items as v)
              when List.for_all number_or_date items ->
                Ok (acc @ [ ("quantiles", v) ])
            | Some _ -> Error ()
          in
          Ok (Json.Object acc)
      | _ -> Error ()
    in
    match type_ with
    | "text" | "date" | "time" | "datetime" -> value_answer is_string
    | "number" | "duration" -> value_answer is_number
    | "list" -> (
        match get "value" with
        | Some Json.Null -> Ok (Json.Object [ ("value", Json.Null) ])
        | Some (Json.Array items as value)
          when List.for_all (fun v -> is_string v || is_number v) items ->
            let* acc = Ok [ ("value", value) ] in
            let* acc =
              match get "spans" with
              | None -> Ok acc
              | Some (Json.Array spans as v)
                when List.for_all is_span spans ->
                  Ok (acc @ [ ("spans", v) ])
              | Some _ -> Error ()
            in
            let* acc = opt_number "confidence" "confidence" acc in
            Ok (Json.Object acc)
        | _ -> Error ())
    | "estimate" -> estimate fields
    | "forecast" -> (
        match (get "value", get "steps") with
        | Some (Json.Array values as value), Some (Json.Array steps)
          when List.for_all number_or_date values ->
            let rec decode_steps acc = function
              | [] -> Ok (List.rev acc)
              | Json.Object step :: rest -> (
                  match estimate step with
                  | Ok decoded -> decode_steps (decoded :: acc) rest
                  | Error () -> Error ())
              | _ :: _ -> Error ()
            in
            let* steps = decode_steps [] steps in
            Ok
              (Json.Object
                 [ ("value", value); ("steps", Json.Array steps) ])
        | _ -> Error ())
    | _ -> Error ()

  type response = {
    answers : (string * Json.t) list;
    usage : Turn.usage option;
    usage_native : Json.t option;
    native : Json.t;
  }

  (* Decode the Cloudflare envelope result. Each requested field
     decodes as its type; unknown types pass through verbatim and
     extra answers are dropped. *)
  let decode_response ~fields envelope =
    let ( let* ) = Result.bind in
    let result =
      match Json.find "result" envelope with
      | Some (Json.Object _ as r) -> r
      | _ -> Json.Object []
    in
    let answers_json =
      match Json.find "answers" result with
      | Some (Json.Object a) -> a
      | _ -> []
    in
    let* answers =
      List.fold_left
        (fun acc (name, field) ->
          let* acc = acc in
          match List.assoc_opt name answers_json with
          | None ->
              invalid_output
                (Printf.sprintf "%s returned no answer for %s" route_name
                   name)
          | Some answer ->
              let type_ =
                match Json.find "type" field with
                | Some (Json.String t) -> t
                | _ -> ""
              in
              if not (is_answer_type type_) then Ok (acc @ [ (name, answer) ])
              else
                match decode_answer type_ answer with
                | Ok decoded -> Ok (acc @ [ (name, decoded) ])
                | Error () ->
                    invalid_output
                      (Printf.sprintf "%s returned an invalid answer for %s"
                         route_name name))
        (Ok []) fields
    in
    let usage_json = Json.find "usage" result in
    let usage =
      Option.map
        (fun usage ->
          let input = Json.find "input_tokens" usage |> Option.map Json.as_float |> Option.join in
          let output = Json.find "output_tokens" usage |> Option.map Json.as_float |> Option.join in
          {
            Turn.empty_usage with
            inputTokens = input;
            outputTokens = output;
            totalTokens = sum_tokens [ input; output ];
          })
        usage_json
    in
    let native =
      let model =
        match Json.find "model" result with
        | Some (Json.String m) -> m
        | _ -> ""
      in
      let entries = [ ("model", Json.String model) ] in
      let entries =
        match Json.find "truncated" result with
        | Some (Json.Bool _ as v) -> entries @ [ ("truncated", v) ]
        | _ -> entries
      in
      let entries =
        match Json.find "state_text" result with
        | Some (Json.String _ as v) -> entries @ [ ("stateText", v) ]
        | _ -> entries
      in
      Json.Object [ (provider, Json.Object entries) ]
    in
    Ok { answers; usage; usage_native = usage_json; native }
end

(* --- Compaction (schema/messages.ts CompactionPart,
   schema/events.ts CompactionResponse, route/client.ts canCompact) --- *)

module Compaction = struct
  type part = {
    provider : string;
    id : string option;
    representation : Turn.compaction_representation;
  }

  let make ~provider ?id representation = { provider; id; representation }

  let part_to_json part =
    let fields =
      [
        ("type", Message.String "compaction");
        ("provider", Message.String part.provider);
      ]
      @ (match part.id with
         | Some id -> [ ("id", Message.String id) ]
         | None -> [])
    in
    Message.Object
      (fields
      @
      match part.representation with
      | Turn.Encrypted encrypted -> [ ("encrypted", Message.String encrypted) ]
      | Turn.Summary text ->
          [
            ( "text",
              match text with
              | Some text -> Message.String text
              | None -> Message.Null );
          ])

  (* Exactly one typed representation: encrypted xor text. *)
  let part_of_json = function
    | Message.Object fields -> (
        let field name = List.assoc_opt name fields in
        match field "provider" with
        | Some (Message.String provider) -> (
            let id =
              match field "id" with
              | Some (Message.String id) -> Some id
              | _ -> None
            in
            match (field "encrypted", field "text") with
            | Some (Message.String encrypted), None ->
                Some { provider; id; representation = Turn.Encrypted encrypted }
            | None, Some (Message.String text) ->
                Some
                  { provider; id; representation = Turn.Summary (Some text) }
            | None, Some Message.Null ->
                Some { provider; id; representation = Turn.Summary None }
            | _ -> None)
        | _ -> None)
    | _ -> None

  let is_compaction json =
    match json with
    | Message.Object fields ->
        List.assoc_opt "type" fields = Some (Message.String "compaction")
        && part_of_json json <> None
    | _ -> false

  (* CompactionResponse: a replacement window, no messages alias. *)
  let response_to_json ~replacement ?usage () =
    Message.Object
      (("replacement", Message.Array replacement)
       ::
       (match usage with
        | Some usage -> [ ("usage", usage) ]
        | None -> []))

  let response_of_json = function
    | Message.Object fields -> (
        match List.assoc_opt "replacement" fields with
        | Some (Message.Array replacement) ->
            Some (replacement, List.assoc_opt "usage" fields)
        | _ -> None)
    | _ -> None

  (* canCompact: endpoint mechanism is the default; trigger needs
     the in-band trigger. Capability lives on the api object, not
     the route name (openai and xai both name theirs "responses"). *)
  type api_compact = { endpoint : bool; trigger : bool }

  let responses_api = { endpoint = true; trigger = true }
  let xai_responses_api = { endpoint = true; trigger = false }
  let no_compact_api = { endpoint = false; trigger = false }

  let can_compact ?mechanism api =
    match mechanism with
    | None | Some "endpoint" -> api.endpoint
    | Some "trigger" -> api.trigger
    | Some _ -> false

  type unsupported = {
    tag : string;
    operation : string;
    provider : string;
    route : string;
    message : string;
  }

  let unsupported_compaction ~provider ~route ?mechanism () =
    match mechanism with
    | Some mechanism when mechanism <> "endpoint" && mechanism <> "trigger" ->
        Error (Printf.sprintf "Unknown compaction mechanism: %s" mechanism)
    | _ ->
        let trigger = mechanism = Some "trigger" in
        Ok
          {
            tag = "Unsupported";
            operation = (if trigger then "compact.trigger" else "compact");
            provider;
            route;
            message =
              Printf.sprintf "%s/%s does not support %s compaction" provider
                route
                (if trigger then "trigger" else "explicit");
          }
end

(* --- RequestEncoding (schema/options.ts, protocols/shared.ts
   compressBodyAsync/buildJsonPost) --- *)

module Request_encoding = struct
  type t = Zstd | Gzip | None_encoding

  let of_string = function
    | "zstd" -> Some Zstd
    | "gzip" -> Some Gzip
    | "none" -> Some None_encoding
    | _ -> None

  let to_string = function
    | Zstd -> "zstd"
    | Gzip -> "gzip"
    | None_encoding -> "none"

  let fast_gzip_threshold = 2 * 1024 * 1024

  (* Resolve like the original resolves tools (PATH with the
     global bin appended); a missing compressor is a plain
     fallback, never a spawn. Child stderr goes to /dev/null:
     the original compresses in-process, so a gzip/zstd error
     line must not leak into the TUI frame. *)
  let run_capture program args input =
    match Which_util.which ~bin:(Global_paths.current ()).bin program with
    | None -> None
    | Some program -> (
        try
          let in_r, in_w = Unix.pipe ~cloexec:true () in
          let out_r, out_w = Unix.pipe ~cloexec:true () in
          (* Parent ends must not leak into the child: a leaked stdin
             write end keeps the compressor from ever seeing EOF. *)
          Unix.set_close_on_exec in_w;
          Unix.set_close_on_exec out_r;
          let devnull =
            Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0o600
          in
          let pid =
            Unix.create_process program (Array.of_list (program :: args)) in_r
              out_w devnull
          in
          Unix.close devnull;
      Unix.close in_r;
      Unix.close out_w;
      let writer =
        Thread.create
          (fun () ->
            (try
               let rec loop offset =
                 if offset < String.length input then
                   let n =
                     Unix.write_substring in_w input offset
                       (String.length input - offset)
                   in
                   loop (offset + n)
               in
               loop 0
             with Unix.Unix_error _ -> ());
            try Unix.close in_w with Unix.Unix_error _ -> ())
          ()
      in
      let buf = Buffer.create 4096 in
      let chunk = Bytes.create 8192 in
      let rec read_loop () =
        let n = Unix.read out_r chunk 0 (Bytes.length chunk) in
        if n > 0 then begin
          Buffer.add_subbytes buf chunk 0 n;
          read_loop ()
        end
      in
      read_loop ();
      Unix.close out_r;
      Thread.join writer;
          match Unix.waitpid [] pid with
          | _, Unix.WEXITED 0 -> Some (Buffer.contents buf)
          | _ -> None
        with Unix.Unix_error _ -> None)

  (* compressBodyAsync: unset/none sends plain JSON; a missing
     compressor or a compression failure also falls back to plain
     JSON instead of failing the request. *)
  let compress text = function
    | None | Some None_encoding -> None
    | Some Gzip ->
        let level =
          if String.length text > fast_gzip_threshold then [ "-1" ] else []
        in
        Option.map
          (fun body -> (Gzip, body))
          (run_capture "gzip" (level @ [ "-cn" ]) text)
    | Some Zstd ->
        Option.map
          (fun body -> (Zstd, body))
          (run_capture "zstd" [ "-q"; "-c" ] text)

  let decompress encoding body =
    match encoding with
    | Gzip -> run_capture "gzip" [ "-dc" ] body
    | Zstd -> run_capture "zstd" [ "-q"; "-dc" ] body
    | None_encoding -> Some body

  (* buildJsonPost header decision: content-type always JSON;
     content-encoding only when compression happened. *)
  let headers ?encoding body =
    match compress body encoding with
    | None -> ([ ("content-type", "application/json") ], body)
    | Some (encoding, compressed) ->
        ( [
            ("content-type", "application/json");
            ("content-encoding", to_string encoding);
          ],
          compressed )
end

(* --- route adapter pipeline (route/client.ts compileRequest +
   requireTerminalEvent, api.ts Api.http, route/protocol.ts
   Protocol.make): a model carries its API value, so routes are
   selected by that value, never by a global registry keyed on the
   API name; a duplicate name compiles with its own protocol. --- *)

module Route_adapter = struct
  type error = {
    tag : string;
    message : string;
    problem : string option;
    route : string option;
  }

  let incomplete_stream_error =
    {
      tag = "Provider";
      message = "The provider response ended unexpectedly.";
      problem = Some "incomplete-stream";
      route = None;
    }

  type tool = { name : string; description : string }

  (* Request messages as content parts; only text parts are named
     here, other parts pass through untouched for the protocol. *)
  type part = Text of string | Other of Json.t
  type message = { role : string; content : part list }

  type ('body, 'frame, 'state) protocol = {
    id : string;
    body_from : message list -> tool list -> 'body;
    body_json : 'body -> Json.t;
    frame : string -> 'frame list;
    initial : unit -> 'state;
    step : 'state -> 'frame -> 'state * Turn.event list;
  }

  type ('body, 'frame, 'state) api = {
    name : string;
    kind : string;
    protocol : ('body, 'frame, 'state) protocol;
    path : string;
    base_url : string option;
  }

  let http ~name ~kind ~protocol ~path =
    { name; kind; protocol; path; base_url = None }

  (* api.with: a copy naming its host; the original is unchanged. *)
  let with_base_url api base_url = { api with base_url = Some base_url }

  type ('body, 'frame, 'state) model = {
    id : string;
    provider : string;
    api : ('body, 'frame, 'state) api;
  }

  type ('body, 'frame, 'state) request = {
    model : ('body, 'frame, 'state) model;
    messages : message list;
    tools : tool list;
  }

  let request ~model ~prompt =
    {
      model;
      messages = [ { role = "user"; content = [ Text prompt ] } ];
      tools = [];
    }

  type 'body prepared = { api : string; body : 'body; url : string }

  (* compileRequest: the model's own API builds the body; a model
     with no base URL fails before any I/O. *)
  let compile request =
    match request.model.api.base_url with
    | None ->
        Error
          {
            tag = "InvalidRequest";
            message =
              Printf.sprintf "%s/%s needs a baseURL" request.model.provider
                request.model.api.name;
            problem = None;
            route = None;
          }
    | Some base_url ->
        Ok
          {
            api = request.model.api.name;
            body =
              request.model.api.protocol.body_from request.messages
                request.tools;
            url = base_url ^ request.model.api.path;
          }

  (* requireTerminalEvent: only a finish event is terminal; raw
     events may trail it, any other event after it is an error, and
     ending without one is the incomplete-stream error. *)
  let require_terminal ~route events =
    let rec go terminal = function
      | [] -> if terminal then Ok events else Error incomplete_stream_error
      | event :: rest ->
          let type_ = Turn.event_type event in
          if terminal && type_ <> "raw" then
            Error
              {
                tag = "InvalidOutput";
                message =
                  Printf.sprintf
                    "Provider emitted %s after the terminal event" type_;
                problem = None;
                route = Some route;
              }
          else go (terminal || type_ = "finish") rest
    in
    go false events

  (* The route pipeline: compile, send the JSON body, frame the
     response bytes, step the protocol state into normalized
     events, require the terminal event. *)
  let stream ~send request =
    match compile request with
    | Error error -> Error error
    | Ok prepared ->
        let response =
          send ~url:prepared.url
            ~body:
              (Json.to_string
                 (request.model.api.protocol.body_json prepared.body))
        in
        let _, events =
          List.fold_left
            (fun (state, events) frame ->
              let state, raised =
                request.model.api.protocol.step state frame
              in
              (state, events @ raised))
            (request.model.api.protocol.initial (), [])
            (request.model.api.protocol.frame response)
        in
        require_terminal ~route:prepared.api events

  (* generate is the same pipeline folded into a response. *)
  let generate ~send request =
    match stream ~send request with
    | Error error -> Error error
    | Ok events -> (
        match Turn.complete (Turn.fold events) with
        | Ok response -> Ok response
        | Error message ->
            Error
              {
                tag = "Provider";
                message;
                problem = Some "incomplete-stream";
                route = None;
              })
end
