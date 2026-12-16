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

let rec sanitize_json = function
  | Json.String s -> Json.String (sanitize_surrogates s)
  | Json.Array items -> Json.Array (List.map sanitize_json items)
  | Json.Object fields ->
      Json.Object
        (List.map
           (fun (key, value) -> (sanitize_surrogates key, sanitize_json value))
           fields)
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
   | Turn.Tool_result { id; name; namespace; result; providerExecuted; native }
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
   | Turn.Step_start _ | Turn.Tool_input_start _ | Turn.Tool_input_delta _
   | Turn.Tool_input_end _ | Turn.Raw _ ->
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
