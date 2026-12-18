(* OpenAPI document post-processing, mirroring
   packages/protocol/script/openapi-parameters.ts and
   openapi-stabilize.ts. Pure JSON transforms. *)

let remove_field name fields = List.filter (fun (k, _) -> k <> name) fields

let is_description = function
  | Json.Object [ ("description", Json.String _) ] -> true
  | _ -> false

let description_of = function
  | Json.Object [ ("description", Json.String s) ] -> Some s
  | _ -> None

(* liftParameterDescriptions: move schema.description (or a lone
   {description} allOf member) onto the parameter itself. *)
let lift_parameter parameter =
  match parameter with
  | Json.Object fields -> (
      match (Json.find "description" parameter, Json.find "schema" parameter) with
      | Some _, _ | _, None -> parameter
      | None, Some (Json.Object schema) ->
          let all_of =
            match Json.find "allOf" (Json.Object schema) with
            | Some (Json.Array members) -> members
            | _ -> []
          in
          let description =
            match List.find_map description_of all_of with
            | Some _ as found -> found
            | None -> (
                match Json.find "description" (Json.Object schema) with
                | Some (Json.String s) -> Some s
                | _ -> None)
          in
          (match description with
           | None -> parameter
           | Some description ->
               let rest =
                 schema |> remove_field "description" |> remove_field "allOf"
               in
               let kept =
                 List.filter (fun m -> not (is_description m)) all_of
               in
               let schema' =
                 match kept with
                 | [] -> Json.Object rest
                 | [ single ] when rest = [] -> single
                 | _ -> Json.Object (rest @ [ ("allOf", Json.Array kept) ])
               in
               Json.Object
                 (List.map
                    (fun (k, v) -> if k = "schema" then (k, schema') else (k, v))
                    fields
                 @ [ ("description", Json.String description) ]))
      | None, Some _ -> parameter)
  | _ -> parameter

let lift_parameter_descriptions document =
  match document with
  | Json.Object fields -> (
      match Json.find "paths" document with
      | Some (Json.Object paths) ->
          let paths =
            List.map
              (fun (path, item) ->
                match item with
                | Json.Object operations ->
                    ( path,
                      Json.Object
                        (List.map
                           (fun (method_, operation) ->
                             match operation with
                             | Json.Object op_fields -> (
                                 match Json.find "parameters" operation with
                                 | Some (Json.Array params) ->
                                     ( method_,
                                       Json.Object
                                         (List.map
                                            (fun (k, v) ->
                                              if k = "parameters" then
                                                ( k,
                                                  Json.Array
                                                    (List.map lift_parameter
                                                       params) )
                                              else (k, v))
                                            op_fields) )
                                 | _ -> (method_, operation))
                             | _ -> (method_, operation))
                           operations) )
                | _ -> (path, item))
              paths
          in
          Json.Object
            (List.map
               (fun (k, v) -> if k = "paths" then (k, Json.Object paths) else (k, v))
               fields)
      | _ -> document)
  | _ -> document

(* --- stabilizeOpenApi --- *)

let prefix = "#/components/schemas/"

let starts_with p s =
  String.length s >= String.length p && String.sub s 0 (String.length p) = p

let ref_name = function
  | Json.String value when starts_with prefix value ->
      Some
        (String.sub value (String.length prefix)
           (String.length value - String.length prefix))
  | _ -> None

let rec rename_refs rename node =
  match node with
  | Json.Array items -> Json.Array (List.map (rename_refs rename) items)
  | Json.Object fields ->
      Json.Object
        (List.map
           (fun (key, value) ->
             match if key = "$ref" then ref_name value else None with
             | Some name -> (key, Json.String (prefix ^ rename name))
             | None -> (key, rename_refs rename value))
           fields)
  | other -> other

(* Sorted keys, references to inline components replaced by content. *)
let rec canonical inline seen node =
  match node with
  | Json.Array items -> Json.Array (List.map (canonical inline seen) items)
  | Json.Object fields ->
      Json.Object
        (fields
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        |> List.map (fun (key, value) ->
               match if key = "$ref" then ref_name value else None with
               | Some name when List.mem_assoc name inline ->
                   if List.mem name seen then
                     failwith ("Recursive anonymous OpenAPI component: " ^ name)
                   else
                     ( key,
                       canonical inline (name :: seen)
                         (List.assoc name inline) )
               | _ -> (key, canonical inline seen value)))
  | other -> other

let shape ?(inline = []) node = Json.to_string (canonical inline [] node)

let strip_suffix_digits name =
  let rec go i =
    if i > 0 && name.[i - 1] >= '0' && name.[i - 1] <= '9' then go (i - 1)
    else i
  in
  String.sub name 0 (go (String.length name))

let strip_underscore_digits name =
  (* name.replace(/_\d+$/, "") / name.replace(/_\d*$/, "") variants *)
  let n = String.length name in
  let rec digits i =
    if i > 0 && name.[i - 1] >= '0' && name.[i - 1] <= '9' then digits (i - 1)
    else i
  in
  let i = digits n in
  if i < n && i > 0 && name.[i - 1] = '_' then String.sub name 0 (i - 1)
  else if i = n && n > 0 && name.[n - 1] = '_' then String.sub name 0 (n - 1)
  else name

let encoded_base name =
  (* /^(.+Encoded)_\d+$/ *)
  let base = strip_underscore_digits name in
  if base <> name && String.length base >= 7
     && String.sub base (String.length base - 7) 7 = "Encoded"
  then Some base
  else None

let schemas_of document =
  match Json.find "components" document with
  | Some components -> (
      match Json.find "schemas" components with
      | Some (Json.Object schemas) -> schemas
      | _ -> [])
  | None -> []

let with_schemas document schemas =
  match document with
  | Json.Object fields ->
      Json.Object
        (List.map
           (fun (k, v) ->
             if k = "components" then
               match v with
               | Json.Object comp ->
                   ( k,
                     Json.Object
                       (List.map
                          (fun (k2, v2) ->
                            if k2 = "schemas" then (k2, Json.Object schemas)
                            else (k2, v2))
                          comp) )
               | _ -> (k, v)
             else (k, v))
           fields)
  | _ -> document

(* collapseCopies: fold <Name>_<N> into <Name> only when deeply equal,
   treating references to copies as references to originals while
   those copies still fold. *)
let collapse_copies document =
  let schemas = schemas_of document in
  let copies =
    List.filter_map
      (fun (name, _) ->
        let original = strip_underscore_digits name in
        if original <> name && List.mem_assoc original schemas then
          Some (name, original)
        else None)
      schemas
  in
  let rec resolve copies name =
    match List.assoc_opt name copies with
    | Some original -> resolve copies original
    | None -> name
  in
  let rec prune copies =
    let folded name =
      shape (rename_refs (resolve copies) (List.assoc name schemas))
    in
    let kept =
      List.filter
        (fun (copy, original) -> folded copy = folded original)
        copies
    in
    if List.length kept = List.length copies then copies else prune kept
  in
  let copies = prune copies in
  if copies = [] then document
  else
    let result = rename_refs (resolve copies) document in
    with_schemas result
      (List.filter
         (fun (name, _) -> not (List.mem_assoc name copies))
         (schemas_of result))

let stabilize document =
  let schemas = schemas_of document in
  let families =
    List.filter
      (fun name -> List.mem_assoc name schemas)
      [ "Union_"; "Objects_"; "Arrays_" ]
  in
  let encoded =
    List.filter_map (fun (name, _) -> encoded_base name) schemas
  in
  let anonymous =
    List.filter
      (fun (name, _) ->
        List.mem (strip_suffix_digits name) families
        || List.mem (strip_underscore_digits name) encoded)
      schemas
  in
  let renames =
    List.map
      (fun (name, schema) ->
        let hash =
          String.sub
            (Provider_bedrock.sha256_hex (shape ~inline:anonymous schema))
            0 12
        in
        (name, strip_underscore_digits name ^ "_" ^ hash))
      anonymous
  in
  let rename name = Option.value (List.assoc_opt name renames) ~default:name in
  let result = rename_refs rename document in
  let stable =
    List.fold_left
      (fun acc (name, schema) ->
        let target = rename name in
        (match List.assoc_opt target acc with
         | Some previous when shape previous <> shape schema ->
             failwith
               ("Content-addressed OpenAPI component collision: " ^ target)
         | _ -> ());
        if List.mem_assoc target acc then acc else acc @ [ (target, schema) ])
      [] (schemas_of result)
  in
  let stable =
    List.sort (fun (a, _) (b, _) -> String.compare a b) stable
  in
  collapse_copies (with_schemas result stable)

(* --- bundled document (full schema snapshot) --- *)

let base64_decode text =
  let value = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | '=' -> -1
    | _ -> -2
  in
  let length = String.length text in
  if length mod 4 <> 0 then None
  else
    let buf = Buffer.create (length / 4 * 3) in
    let ok = ref true in
    let rec loop i =
      if i < length && !ok then begin
        let v j = value text.[i + j] in
        let a, b, c, d = (v 0, v 1, v 2, v 3) in
        if a < 0 || b < 0 || c = -2 || d = -2 then ok := false
        else begin
          Buffer.add_char buf (Char.chr ((a lsl 2) lor (b lsr 4)));
          if c >= 0 then
            Buffer.add_char buf (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
          if d >= 0 && c >= 0 then
            Buffer.add_char buf (Char.chr (((c land 3) lsl 6) lor d))
        end;
        loop (i + 4)
      end
    in
    loop 0;
    if !ok then Some (Buffer.contents buf) else None

let gunzip_text text =
  match Which_util.which ~bin:(Global_paths.current ()).bin "gzip" with
  | None -> None
  | Some gzip -> (
      try
        let in_read, in_write = Unix.pipe ~cloexec:true () in
        let out_read, out_write = Unix.pipe ~cloexec:true () in
        (* /dev/null, not the terminal: gzip errors must not leak
           into the TUI (the original decompresses in-process). *)
        let devnull =
          Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0o600
        in
        let pid =
          Unix.create_process gzip [| gzip; "-dc" |] in_read out_write devnull
        in
        Unix.close devnull;
        Unix.close in_read;
        Unix.close out_write;
    let writer =
      Thread.create
        (fun () ->
          (try
             let channel = Unix.out_channel_of_descr in_write in
             output_string channel text;
             close_out channel
           with _ -> ()))
        ()
    in
    let channel = Unix.in_channel_of_descr out_read in
    let buf = Buffer.create 65536 in
    (try
       while true do
         Buffer.add_channel buf channel 65536
       done
     with End_of_file -> ());
    close_in_noerr channel;
    ignore (Thread.join writer);
        match Unix.waitpid [] pid with
        | _, Unix.WEXITED 0 -> Some (Buffer.contents buf)
        | _ -> None
      with _ -> None)

let document_cache : string option ref = ref None

(* The full HttpApi document text, decoded once. None only when
   gzip is unavailable; callers fall back to the generated
   paths-only document. *)
let document_text () =
  match !document_cache with
  | Some text -> Some text
  | None -> (
      match
        Option.bind (base64_decode Openapi_snapshot.gzip_base64) gunzip_text
      with
      | Some text when String.length text = Openapi_snapshot.raw_length ->
          document_cache := Some text;
          Some text
      | _ -> None)

let web_shell_cache : string option ref = ref None

(* The web UI shell HTML (original GET /doc fallback), decoded
   once. None only when gzip is unavailable; callers fall back
   to the minimal shell. *)
let web_shell_text () =
  match !web_shell_cache with
  | Some text -> Some text
  | None -> (
      match
        Option.bind (base64_decode Web_shell_snapshot.gzip_base64)
          gunzip_text
      with
      | Some text when String.length text = Web_shell_snapshot.raw_length ->
          web_shell_cache := Some text;
          Some text
      | _ -> None)
