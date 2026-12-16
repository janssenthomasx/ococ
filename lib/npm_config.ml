(* NpmConfig (util/src/npm-config.ts): flattened npm config for a
   directory. The original delegates to @npmcli/config; this reads
   the project .npmrc and applies the same flattening the tests
   observe: hyphenated keys camelCase, boolean values, key[]
   lists, scoped registry keys kept verbatim. Load failure is {}. *)

let camel key =
  let buf = Buffer.create (String.length key) in
  let upper = ref false in
  String.iter
    (fun c ->
      if c = '-' then upper := true
      else if !upper then (
        Buffer.add_char buf (Char.uppercase_ascii c);
        upper := false)
      else Buffer.add_char buf c)
    key;
  Buffer.contents buf

let parse_value raw =
  match String.trim raw with
  | "true" -> Json.Bool true
  | "false" -> Json.Bool false
  | "null" -> Json.Null
  | value -> Json.String value

let load dir =
  let path = Filename.concat dir ".npmrc" in
  match (try Some (open_in path) with Sys_error _ -> None) with
  | None -> []
  | Some channel ->
      let entries = ref [] in
      let set key value =
        entries :=
          (key, value)
          :: List.filter (fun (existing, _) -> existing <> key) !entries
      in
      (try
         while true do
           let line = String.trim (input_line channel) in
           if line <> "" && line.[0] <> '#' && line.[0] <> ';' then
             match String.index_opt line '=' with
             | None -> set (camel line) (Json.Bool true)
             | Some index ->
                 let key =
                   String.trim (String.sub line 0 index)
                 in
                 let raw =
                   String.sub line (index + 1)
                     (String.length line - index - 1)
                 in
                 if
                   String.length key > 2
                   && String.sub key (String.length key - 2) 2 = "[]"
                 then
                   let key =
                     camel (String.sub key 0 (String.length key - 2))
                   in
                   let existing =
                     match List.assoc_opt key !entries with
                     | Some (Json.Array items) -> items
                     | _ -> []
                   in
                   set key (Json.Array (existing @ [ parse_value raw ]))
                 else if String.contains key ':' then
                   (* scoped keys like @acme:registry stay verbatim *)
                   set key (parse_value raw)
                 else set (camel key) (parse_value raw)
         done
       with End_of_file -> ());
      close_in channel;
      List.rev !entries

let registry dir =
  let config = load dir in
  let registry =
    match List.assoc_opt "registry" config with
    | Some (Json.String value) -> value
    | _ -> "https://registry.npmjs.org"
  in
  if String.length registry > 0 && registry.[String.length registry - 1] = '/'
  then String.sub registry 0 (String.length registry - 1)
  else registry
