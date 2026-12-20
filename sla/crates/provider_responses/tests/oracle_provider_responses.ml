(* Differential oracle for provider_responses: runs the real
   lib/provider_responses.ml (oracle_src copy, with its real
   dependency modules) over the case list mirrored in
   provider_responses_harness.sla and prints one escaped line
   per observation. *)

module Pr = Provider_responses
module Po = Provider_openai
module Media = Ai_core.Media
module Part = Ai_core.Content_part

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" code)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let opt = function None -> "-" | Some s -> esc s
let bool_s b = if b then "1" else "0"
let opt_bool = function None -> "-" | Some b -> bool_s b
let opt_int = function None -> "-" | Some i -> string_of_int i

let opt_float = function
  | None -> "-"
  | Some f -> Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let rec show_json = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i" ^ string_of_int i
  | Message.Float f -> Printf.sprintf "f%016Lx" (Int64.bits_of_float f)
  | Message.String s -> "s:" ^ esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map show_json items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ show_json v) fields)
      ^ "}"

let rec show_jsont = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number n -> "n:" ^ esc n
  | Json.String s -> "s:" ^ esc s
  | Json.Array items ->
      "[" ^ String.concat "," (List.map show_jsont items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ show_jsont v) fields)
      ^ "}"

let show_native = function
  | None -> "-"
  | Some entries ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ show_json v) entries)
      ^ "}"

let show_error (e : Pr.error) =
  String.concat ":"
    [
      esc e.message;
      esc e.problem;
      opt_int e.status;
      opt e.code;
      opt_int e.retry_after_ms;
      opt e.body;
      (match e.http with
       | None -> "-"
       | Some h ->
           esc h.Provider_error.url
           ^ "@" ^ string_of_int h.Provider_error.status);
      opt e.cause;
    ]

let show_usage = function
  | None -> "-"
  | Some (u : Turn.usage) ->
      String.concat ":"
        [
          opt_float u.contextTokens;
          opt_float u.inputTokens;
          opt_float u.outputTokens;
          opt_float u.nonCachedInputTokens;
          opt_float u.cacheReadInputTokens;
          opt_float u.cacheWriteInputTokens;
          opt_float u.reasoningTokens;
          opt_float u.totalTokens;
          opt_float u.cost_usd;
          opt u.cost_source;
        ]

let finish_s = function
  | Turn.Stop -> "stop"
  | Turn.Length -> "length"
  | Turn.Tool_calls -> "tool-calls"
  | Turn.Content_filter -> "content-filter"
  | Turn.Error -> "error"
  | Turn.Unknown -> "unknown"

let show_event = function
  | Turn.Step_start { index } -> "step-start:" ^ string_of_int index
  | Turn.Text_start { id; native } ->
      "text-start:" ^ esc id ^ ":" ^ show_native native
  | Turn.Text_delta { id; text; native } ->
      "text-delta:" ^ esc id ^ ":" ^ esc text ^ ":"
      ^ show_native native
  | Turn.Text_end { id; text; native } ->
      "text-end:" ^ esc id ^ ":" ^ opt text ^ ":"
      ^ show_native native
  | Turn.Reasoning_start { id; native } ->
      "reasoning-start:" ^ esc id ^ ":" ^ show_native native
  | Turn.Reasoning_delta { id; text; native } ->
      "reasoning-delta:" ^ esc id ^ ":" ^ esc text ^ ":"
      ^ show_native native
  | Turn.Reasoning_end { id; text; native } ->
      "reasoning-end:" ^ esc id ^ ":" ^ opt text ^ ":"
      ^ show_native native
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native }
    ->
      "tool-input-start:" ^ esc id ^ ":" ^ esc name ^ ":"
      ^ opt namespace ^ ":" ^ opt_bool providerExecuted ^ ":"
      ^ show_native native
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      "tool-input-delta:" ^ esc id ^ ":" ^ esc name ^ ":"
      ^ opt namespace ^ ":" ^ esc text
  | Turn.Tool_input_end { id; name; namespace; native } ->
      "tool-input-end:" ^ esc id ^ ":" ^ esc name ^ ":"
      ^ opt namespace ^ ":" ^ show_native native
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      "tool-input-error:" ^ esc id ^ ":" ^ esc name ^ ":"
      ^ opt namespace ^ ":" ^ esc raw
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native }
    ->
      "tool-call:" ^ esc id ^ ":" ^ esc name ^ ":" ^ opt namespace
      ^ ":" ^ show_json input ^ ":" ^ opt_bool providerExecuted
      ^ ":" ^ show_native native
  | Turn.Tool_result
      { id; name; namespace; result; providerExecuted; native; metadata }
    ->
      "tool-result:" ^ esc id ^ ":" ^ esc name ^ ":" ^ opt namespace
      ^ ":" ^ show_json result ^ ":" ^ opt_bool providerExecuted
      ^ ":" ^ show_native native ^ ":" ^ show_native metadata
  | Turn.Tool_progress { id; metadata } ->
      "tool-progress:" ^ esc id ^ ":" ^ show_native (Some metadata)
  | Turn.Step_finish { index; finish; usage; native } ->
      "step-finish:" ^ string_of_int index ^ ":"
      ^ finish_s finish.Turn.reason ^ ":" ^ opt finish.Turn.detail
      ^ ":" ^ opt finish.Turn.raw ^ ":" ^ show_usage usage ^ ":"
      ^ show_native native
  | Turn.Finish { finish; usage; native } ->
      "finish:" ^ finish_s finish.Turn.reason ^ ":"
      ^ opt finish.Turn.detail ^ ":" ^ opt finish.Turn.raw ^ ":"
      ^ show_usage usage ^ ":" ^ show_native native
  | Turn.Compaction { provider; id; representation } ->
      "compaction:" ^ esc provider ^ ":" ^ opt id ^ ":"
      ^ (match representation with
         | Turn.Encrypted s -> "enc:" ^ esc s
         | Turn.Summary s -> "sum:" ^ opt s)
  | Turn.Raw json -> "raw:" ^ show_json json

let print label value = print_endline (label ^ " " ^ value)

let print_json_res label f =
  match (try Ok (f ()) with Failure msg -> Error msg) with
  | Ok json -> print label ("ok " ^ show_json json)
  | Error msg -> print label ("raise:" ^ esc msg)

let print_json_list label f =
  match (try Ok (f ()) with Failure msg -> Error msg) with
  | Ok items ->
      print label
        ("ok [" ^ String.concat "," (List.map show_json items) ^ "]")
  | Error msg -> print label ("raise:" ^ esc msg)

let print_result label = function
  | Ok events ->
      print label ("ok " ^ string_of_int (List.length events));
      List.iter (fun ev -> print (label ^ "-ev") (show_event ev)) events
  | Error e -> print label ("error " ^ show_error e)

(* ---- constructors shared with the harness ---- *)

let obj fields = Message.Object fields
let str s = Message.String s
let int i = Message.Int i
let float f = Message.Float f
let bool b = Message.Bool b
let arr items = Message.Array items

let schema_text =
  obj
    [
      ("type", str "object");
      ( "properties",
        obj [ ("input", obj [ ("type", str "string") ]) ] );
      ("required", arr [ str "input" ]);
    ]

let schema_options =
  obj
    [
      ("type", str "object");
      ( "properties",
        obj
          [
            ("input", obj [ ("type", str "string") ]);
            ( "mode",
              obj
                [
                  ("type", str "string");
                  ("enum", arr [ str "fast"; str "slow" ]);
                ] );
          ] );
      ("required", arr [ str "input" ]);
    ]

let tool ?async_ ?native ?freeform name description input_schema : Pr.tool =
  { name; description; input_schema; async_; native; freeform }

let fn_tool name =
  tool name ("desc " ^ name)
    (obj [ ("type", str "object"); ("properties", obj []) ])

let custom_text_tool name =
  tool name ("desc " ^ name) schema_text
    ~freeform:(Ai_freeform.Text (Some "input"))

let custom_lark_tool name =
  tool name ("desc " ^ name) schema_text
    ~freeform:
      (Ai_freeform.Lark
         { grammar = "start: /[a-z]+/"; field = Some "input" })

let custom_regex_tool name =
  tool name ("desc " ^ name) schema_text
    ~freeform:
      (Ai_freeform.Regex { pattern = "[a-z]+"; field = Some "input" })

let custom_options_tool name =
  tool name ("desc " ^ name) schema_options
    ~freeform:(Ai_freeform.Text (Some "input"))

let call ?native id name input : Pr.tool_call = { id; name; input; native }

let asset_bytes data media_type =
  { Media.source = Media.Bytes { data; media_type }; media_type }

let asset_base64 data media_type =
  { Media.source = Media.Base64 { data; media_type }; media_type }

let asset_url url media_type =
  {
    Media.source = Media.Url { url; media_type; expires_at = None };
    media_type = Option.value media_type ~default:"application/octet-stream";
  }

let asset_ref provider id media_type =
  {
    Media.source = Media.Ref { provider; id; media_type };
    media_type = Option.value media_type ~default:"application/octet-stream";
  }

let media_part ?filename ?native asset =
  Part.Media { asset; filename; native }

let request ?(provider = "openai") ?(model = "gpt-x") messages =
  Pr.default_request ~provider ~model messages

let () =
  (* constants + defaults *)
  print "adapter" (esc Pr.adapter);
  print "name" (esc Pr.name);
  print "base" (esc Pr.default_base_url);
  print "path" (esc Pr.path);
  List.iter
    (fun provider ->
      let r = request ~provider [] in
      print ("default-key-" ^ provider) (opt r.native_tool_key))
    [ "openai"; "alibaba"; "meta"; "azure"; "" ];
  print_json_res "body-default" (fun () -> Pr.body (request []));
  (* json conversions *)
  let samples =
    [
      Message.Null;
      bool true;
      int (-42);
      float 2.5;
      float 3.0;
      float 1e21;
      float (-0.0);
      str "a\"b\\c\nd";
      arr [ int 1; str "x"; Message.Null ];
      obj [ ("k", float 0.1); ("n", arr []) ];
    ]
  in
  List.iteri
    (fun i sample ->
      print
        ("json-of-message-" ^ string_of_int i)
        (show_jsont (Pr.json_of_message sample));
      print
        ("json-to-string-" ^ string_of_int i)
        (esc (Pr.json_to_string sample)))
    samples;
  let number_samples =
    [
      "0"; "-7"; "4611686018427387903"; "4611686018427387904"; "2.5";
      "1e3"; "0x10"; "abc"; ""; "1_000"; "+5";
    ]
  in
  List.iteri
    (fun i n ->
      print
        ("message-of-json-num-" ^ string_of_int i)
        (show_json (Pr.message_of_json (Json.Number n))))
    number_samples;
  print "message-of-json-obj"
    (show_json
       (Pr.message_of_json
          (Json.Object
             [ ("a", Json.Array [ Json.Number "1.5"; Json.Bool false ]) ])));
  (* custom_tools *)
  let tools =
    [
      fn_tool "plain";
      custom_text_tool "ctext";
      custom_lark_tool "clark";
      custom_regex_tool "cregex";
      custom_options_tool "copts";
      tool "cnative" "d" schema_text
        ~native:(obj [ ("openai", obj [ ("type", str "web_search") ]) ])
        ~freeform:(Ai_freeform.Text (Some "input"));
      tool "cnoformat" "d" schema_text;
    ]
  in
  List.iter
    (fun (label, formats) ->
      let customs = Pr.custom_tools tools formats in
      print ("custom-tools-" ^ label)
        (String.concat ","
           (List.map
              (fun (name, (c : Ai_freeform.custom)) ->
                esc name ^ ":" ^ esc c.field ^ ":"
                ^ bool_s (c.options <> None))
              customs)))
    [
      ("none", []);
      ("text", [ "text" ]);
      ("all", [ "text"; "lark"; "regex" ]);
      ("lark", [ "lark" ]);
    ];
  (* lower_system *)
  print_json_list "system-empty" (fun () -> Pr.lower_system []);
  print_json_list "system-blank" (fun () -> Pr.lower_system [ "" ]);
  print_json_list "system-join" (fun () ->
      Pr.lower_system [ "a"; ""; "b" ]);
  (* lower_media_part *)
  let media_cases =
    [
      ("img-url", asset_url "https://x/y.png" (Some "image/png"), None, None);
      ( "img-bytes",
        asset_bytes "\x89PNGdata" "image/png",
        None,
        None );
      ( "img-b64-detail",
        asset_base64 "aGVsbG8=" "image/jpeg",
        None,
        Some (obj [ ("openai", obj [ ("detail", str "low") ]) ]) );
      ( "img-detail-bad",
        asset_base64 "aGVsbG8=" "image/jpeg",
        None,
        Some (obj [ ("openai", obj [ ("detail", int 3) ]) ]) );
      ( "img-detail-other-provider",
        asset_base64 "aGVsbG8=" "image/jpeg",
        None,
        Some (obj [ ("azure", obj [ ("detail", str "high") ]) ]) );
      ( "img-ref",
        asset_ref "openai" "file_1" (Some "image/png"),
        None,
        None );
      ( "video-ref-same",
        asset_ref "openai" "file_2" (Some "video/mp4"),
        None,
        None );
      ( "video-ref-other",
        asset_ref "azure" "file_3" (Some "video/mp4"),
        None,
        None );
      ( "video-url",
        asset_url "https://x/v.mp4" (Some "video/mp4"),
        None,
        None );
      ( "audio-b64",
        asset_base64 "UklGRg==" "audio/wav; codecs=pcm",
        None,
        None );
      ( "file-url",
        asset_url "https://x/doc.pdf" (Some "application/pdf"),
        None,
        Some (obj [ ("openai", obj [ ("detail", str "high") ]) ]) );
      ( "file-pdf-bytes",
        asset_bytes "%PDF-1.4" "application/pdf",
        None,
        None );
      ( "file-named",
        asset_base64 "aGVsbG8=" "text/plain",
        Some "notes.txt",
        None );
      ( "file-unnamed",
        asset_base64 "aGVsbG8=" "application/zip",
        None,
        None );
      ( "file-ref",
        asset_ref "openai" "file_4" (Some "application/pdf"),
        None,
        None );
      ( "img-uppercase-type",
        asset_base64 "aGVsbG8=" "IMAGE/PNG; charset=binary",
        None,
        None );
    ]
  in
  List.iter
    (fun (label, asset, filename, native) ->
      print_json_res ("media-" ^ label) (fun () ->
          Pr.lower_media_part ?native asset filename))
    media_cases;
  print_json_res "media-provider-azure" (fun () ->
      Pr.lower_media_part ~provider:"azure"
        ~native:(obj [ ("azure", obj [ ("detail", str "high") ]) ])
        (asset_base64 "aGVsbG8=" "image/png")
        None);
  print_json_res "part-text" (fun () ->
      Pr.lower_content_part (Part.Text "hello"));
  print_json_res "part-media" (fun () ->
      Pr.lower_content_part
        (media_part (asset_url "https://x/a.png" (Some "image/png"))));
  (* lower_message *)
  let lower1 label ?(custom = []) ?(call_names = []) message =
    print_json_list ("msg-" ^ label) (fun () ->
        Pr.lower_message ~provider:"openai" ~custom ~call_names message)
  in
  lower1 "system" (Po.System "sys");
  lower1 "system-update" (Po.System_update "upd");
  lower1 "user" (Po.User "hi");
  lower1 "user-empty" (Po.User "");
  lower1 "assistant-plain"
    (Po.Assistant
       {
         text = "answer";
         reasoning = Some "thinking";
         reasoning_parts = [];
         tool_calls =
           [ call "call_1" "plain" (obj [ ("x", int 1) ]) ];
       });
  lower1 "assistant-empty"
    (Po.Assistant
       { text = ""; reasoning = None; reasoning_parts = []; tool_calls = [] });
  lower1 "assistant-reasoning-empty"
    (Po.Assistant
       {
         text = "";
         reasoning = Some "";
         reasoning_parts = [];
         tool_calls = [];
       });
  let reasoning_parts =
    [
      ("first", Some [ ("openai", obj [ ("itemId", str "rs_1"); ("reasoningEncryptedContent", str "enc1") ]) ]);
      ("second", Some [ ("openai", obj [ ("itemId", str "rs_1"); ("reasoningEncryptedContent", Message.Null) ]) ]);
      ("third", Some [ ("openai", obj [ ("itemId", str "rs_1"); ("reasoningEncryptedContent", str "enc2") ]) ]);
      ("", Some [ ("openai", obj [ ("itemId", str "rs_2"); ("reasoningEncryptedContent", str "enc3") ]) ]);
      ("", Some [ ("openai", obj [ ("itemId", str "rs_3"); ("reasoningEncryptedContent", Message.Null) ]) ]);
      ("dropped-other", Some [ ("azure", obj [ ("itemId", str "rs_4") ]) ]);
      ("bad-id", Some [ ("openai", obj [ ("itemId", str "nounderscore"); ("reasoningEncryptedContent", int 5) ]) ]);
      ("no-native", None);
      ("plain", Some [ ("openai", obj []) ]);
    ]
  in
  lower1 "assistant-reasoning-parts"
    (Po.Assistant
       {
         text = "done";
         reasoning = Some "ignored";
         reasoning_parts;
         tool_calls = [];
       });
  let customs_all = Pr.custom_tools tools [ "text"; "lark"; "regex" ] in
  lower1 "assistant-calls" ~custom:customs_all
    (Po.Assistant
       {
         text = "";
         reasoning = None;
         reasoning_parts = [];
         tool_calls =
           [
             call "call_1" "plain" (obj [ ("x", str "y") ])
               ~native:
                 [ ("openai", obj [ ("itemId", str "fc_1") ]) ];
             call "call_2" "ctext"
               (obj [ ("input", str "raw text") ])
               ~native:
                 [
                   ( "openai",
                     obj
                       [
                         ("itemId", str "ctc_1");
                         ("custom", bool true);
                       ] );
                 ];
             call "call_3" "ctext"
               (obj [ ("input", str "raw2") ])
               ~native:[ ("openai", obj [ ("itemId", str "fc_9") ]) ];
             call "call_4" "copts"
               (obj [ ("input", str "body"); ("mode", str "fast") ]);
             call "call_5" "copts"
               (obj [ ("input", str "body2"); ("mode", str "slow") ])
               ~native:
                 [
                   ( "openai",
                     obj
                       [
                         ("custom", bool true);
                         ( "header",
                           str "// @options: {\"mode\":\"slow\"}" );
                       ] );
                 ];
           ];
       });
  lower1 "compaction-ok"
    (Po.Assistant_compaction
       {
         provider = "openai";
         id = Some "cmp_1";
         encrypted = Some "secret";
         text = None;
       });
  lower1 "compaction-noid"
    (Po.Assistant_compaction
       {
         provider = "openai";
         id = None;
         encrypted = Some "secret";
         text = Some "sum";
       });
  lower1 "compaction-wrong"
    (Po.Assistant_compaction
       {
         provider = "azure";
         id = Some "cmp_1";
         encrypted = Some "secret";
         text = None;
       });
  lower1 "compaction-none"
    (Po.Assistant_compaction
       {
         provider = "openai";
         id = Some "cmp_1";
         encrypted = None;
         text = Some "sum";
       });
  lower1 "assistant-content"
    (Po.Assistant_content
       [
         Part.Text "before ";
         Part.Text "image";
         media_part (asset_base64 "aGVsbG8=" "image/png");
         Part.Text "after";
       ]);
  lower1 "assistant-content-media-only"
    (Po.Assistant_content
       [ media_part (asset_url "https://x/a.png" (Some "image/png")) ]);
  lower1 "assistant-content-empty-text"
    (Po.Assistant_content
       [
         Part.Text "";
         media_part (asset_base64 "aGVsbG8=" "image/png");
       ]);
  lower1 "user-content"
    (Po.User_content
       [
         Part.Text "look";
         media_part ~filename:"a.png"
           (asset_base64 "aGVsbG8=" "image/png");
       ]);
  lower1 "user-content-empty" (Po.User_content []);
  lower1 "effort" (Po.Effort_update (Some "high"));
  lower1 "effort-default" (Po.Effort_update None);
  lower1 "tool-result" ~custom:customs_all
    ~call_names:[ ("call_1", "plain"); ("call_2", "ctext") ]
    (Po.Tool_result { id = "call_1"; content = "result" });
  lower1 "tool-result-custom" ~custom:customs_all
    ~call_names:[ ("call_1", "plain"); ("call_2", "ctext") ]
    (Po.Tool_result { id = "call_2"; content = "result2" });
  lower1 "tool-result-unknown"
    (Po.Tool_result { id = "call_9"; content = "?" });
  lower1 "tool-result-content" ~custom:customs_all
    ~call_names:[ ("call_2", "ctext") ]
    (Po.Tool_result_content
       {
         id = "call_2";
         content =
           [
             Part.Text "see";
             media_part (asset_base64 "aGVsbG8=" "image/png");
           ];
       });
  (* lower_tool / choice *)
  print_json_res "tool-function" (fun () -> Pr.lower_tool (fn_tool "plain"));
  print_json_res "tool-async" (fun () ->
      Pr.lower_tool (tool "a" "d" schema_text ~async_:true));
  print_json_res "tool-async-false" (fun () ->
      Pr.lower_tool (tool "a" "d" schema_text ~async_:false));
  List.iter
    (fun (label, t) ->
      let customs = Pr.custom_tools [ t ] [ "text"; "lark"; "regex" ] in
      print_json_res ("tool-custom-" ^ label) (fun () ->
          Pr.lower_tool ?custom:(List.assoc_opt t.name customs) t))
    [
      ("text", custom_text_tool "ctext");
      ("lark", custom_lark_tool "clark");
      ("regex", custom_regex_tool "cregex");
      ("options", custom_options_tool "copts");
    ];
  let native_tool key type_ =
    tool "hosted" "d" schema_text
      ~native:(obj [ (key, obj [ ("type", str type_) ]) ])
  in
  print_json_res "tool-native-openai" (fun () ->
      Pr.lower_tool (native_tool "openai" "web_search"));
  print_json_res "tool-native-alibaba-ok" (fun () ->
      Pr.lower_tool ~provider:"alibaba"
        (native_tool "alibaba" "code_interpreter"));
  print_json_res "tool-native-alibaba-bad" (fun () ->
      Pr.lower_tool ~provider:"alibaba"
        (native_tool "alibaba" "image_generation"));
  print_json_res "tool-native-meta-ok" (fun () ->
      Pr.lower_tool ~provider:"meta"
        (native_tool "meta" "image_generation"));
  print_json_res "tool-native-meta-bad" (fun () ->
      Pr.lower_tool ~provider:"meta" (native_tool "meta" "code_interpreter"));
  print_json_res "tool-native-generic" (fun () ->
      Pr.lower_tool ~native_tool_key:None (native_tool "openai" "web_search"));
  print_json_res "tool-native-wrong-key" (fun () ->
      Pr.lower_tool (native_tool "azure" "web_search"));
  print_json_res "tool-native-nonobject" (fun () ->
      Pr.lower_tool
        (tool "hosted" "d" schema_text ~native:(str "nope")));
  print_json_res "tool-native-key-override" (fun () ->
      Pr.lower_tool ~provider:"alibaba"
        ~native_tool_key:(Some "meta") (native_tool "meta" "web_search"));
  List.iter
    (fun (label, choice) ->
      print ("choice-" ^ label)
        (show_json (Pr.lower_tool_choice ~custom:customs_all choice)))
    [
      ("auto", Po.Auto);
      ("none", Po.None_choice);
      ("required", Po.Required);
      ("function", Po.Function "plain");
      ("custom", Po.Function "ctext");
    ];
  (* validate_hosted_tool *)
  let validate label json =
    match (try Ok (Pr.validate_hosted_tool json) with Failure m -> Error m) with
    | Ok () -> print ("validate-" ^ label) "ok"
    | Error m -> print ("validate-" ^ label) ("raise:" ^ esc m)
  in
  validate "plain" (obj [ ("type", str "web_search") ]);
  validate "no-type" (obj []);
  validate "image-ok"
    (obj
       [
         ("type", str "image_generation");
         ("action", str "edit");
         ("background", str "transparent");
         ("input_fidelity", str "high");
         ("output_format", str "webp");
         ("quality", str "low");
         ("output_compression", int 50);
         ("partial_images", int 2);
         ("size", str "1024x768");
       ]);
  List.iter
    (fun (label, field) ->
      validate ("image-" ^ label)
        (obj [ ("type", str "image_generation"); field ]))
    [
      ("action", ("action", str "delete"));
      ("action-type", ("action", int 1));
      ("background", ("background", str "red"));
      ("fidelity", ("input_fidelity", str "medium"));
      ("format", ("output_format", str "gif"));
      ("quality", ("quality", str "ultra"));
      ("compression-high", ("output_compression", int 101));
      ("compression-neg", ("output_compression", int (-1)));
      ("compression-float", ("output_compression", float 50.0));
      ("partial-neg", ("partial_images", int (-1)));
      ("partial-str", ("partial_images", str "2"));
      ("size-auto", ("size", str "auto"));
      ("size-zero", ("size", str "0x100"));
      ("size-bad", ("size", str "big"));
      ("size-extra", ("size", str "10x20x30"));
      ("size-type", ("size", int 100));
    ];
  validate "video-ok" (obj [ ("type", str "video_read") ]);
  validate "video-server"
    (obj [ ("type", str "video_read"); ("execution", str "server") ]);
  validate "video-client"
    (obj [ ("type", str "video_read"); ("execution", str "client") ]);
  (* body *)
  let full_options : Pr.options =
    {
      store = Some false;
      metadata = Some [ ("k1", "v1"); ("k2", "v2") ];
      safety_identifier = Some "user-1";
      include_obfuscation = Some true;
      top_logprobs = Some 3;
      reasoning_effort = Some "high";
      reasoning_summary = Some "auto";
      include_ = Some [ "reasoning.encrypted_content" ];
      text_verbosity = Some "low";
      service_tier = Some "flex";
      truncation = Some "auto";
      allowed_tools = Some ("auto", [ "plain"; "ctext" ]);
      max_tool_calls = Some 5;
      parallel_tool_calls = Some false;
    }
  in
  let full_request =
    {
      (request
         [
           Po.User "hello";
           Po.Assistant
             {
               text = "hi";
               reasoning = None;
               reasoning_parts = [];
               tool_calls = [ call "call_1" "plain" (obj []) ];
             };
           Po.Tool_result { id = "call_1"; content = "done" };
         ])
      with
      system = [ "You are helpful." ];
      tools = [ fn_tool "plain"; custom_text_tool "ctext" ];
      freeform_formats = [ "text" ];
      tool_choice = Some Po.Required;
      max_output_tokens = Some 100;
      temperature = Some 0.5;
      top_p = Some 0.9;
      presence_penalty = Some 0.1;
      frequency_penalty = Some (-0.2);
      prompt_cache_key = Some "cache-1";
      options = full_options;
    }
  in
  print_json_res "body-full" (fun () -> Pr.body full_request);
  print_json_res "body-allowed-empty-names" (fun () ->
      Pr.body
        {
          full_request with
          options =
            { full_options with allowed_tools = Some ("auto", []) };
        });
  print_json_res "body-include-empty" (fun () ->
      Pr.body
        {
          (request []) with
          options = { Pr.default_options with include_ = Some [] };
        });
  print_json_res "body-reasoning-mode" (fun () ->
      Pr.body
        {
          (request []) with
          reasoning_mode = Some "pro";
          reasoning_context = Some "all_turns";
        });
  print_json_res "body-persistent" (fun () ->
      Pr.body
        {
          (request
             [
               Po.User "go";
               Po.Assistant
                 {
                   text = "";
                   reasoning = None;
                   reasoning_parts = [];
                   tool_calls = [];
                 };
             ])
          with
          persistent_deadline = Some "2026-12-21T00:00:00Z";
          options =
            { Pr.default_options with reasoning_effort = Some "high" };
          hosted_items =
            [
              obj [ ("type", str "clock_call"); ("call_id", str "c1") ];
              obj [ ("type", str "web_search_call"); ("id", str "ws_1") ];
            ];
        });
  print_json_res "body-timing-filtered" (fun () ->
      Pr.body
        {
          (request [ Po.User "go" ]) with
          hosted_items =
            [
              obj [ ("type", str "reasoning_deadline") ];
              obj [ ("type", str "current_time_reminder") ];
              obj [ ("type", str "clock_call_output") ];
              obj [ ("type", str "web_search_call"); ("id", str "ws_1") ];
              str "raw-item";
            ];
        });
  print_json_res "body-context-management" (fun () ->
      Pr.body
        {
          (request []) with
          context_management = [ Some 1000; None ];
        });
  let layout_request =
    {
      (request [ Po.User "hi" ]) with
      tools =
        [
          fn_tool "plain";
          native_tool "openai" "web_search";
          custom_text_tool "ctext";
        ];
      freeform_formats = [ "text" ];
      hosted_tools = [ obj [ ("type", str "image_generation") ] ];
      tool_updates = [ "add" ];
      tool_update_extension = true;
    }
  in
  print_json_res "body-additional-tools" (fun () -> Pr.body layout_request);
  print_json_res "body-layout-no-extension" (fun () ->
      Pr.body { layout_request with tool_update_extension = false });
  print_json_res "body-layout-context-mgmt" (fun () ->
      Pr.body { layout_request with context_management = [ Some 10 ] });
  print_json_res "body-layout-hosted-only" (fun () ->
      Pr.body
        {
          layout_request with
          tools = [ native_tool "openai" "web_search" ];
        });
  print_json_res "body-choice-hosted" (fun () ->
      Pr.body
        {
          (request []) with
          hosted_tools = [ obj [ ("type", str "web_search") ] ];
          tool_choice = Some (Po.Function "web_search");
        });
  print_json_res "body-choice-function" (fun () ->
      Pr.body
        {
          (request []) with
          tools = [ fn_tool "plain" ];
          tool_choice = Some (Po.Function "plain");
        });
  print_json_res "body-choice-unknown" (fun () ->
      Pr.body
        {
          (request []) with
          tools = [ fn_tool "plain" ];
          tool_choice = Some (Po.Function "nope");
        });
  print_json_res "body-choice-no-tools" (fun () ->
      Pr.body { (request []) with tool_choice = Some Po.Auto });
  print_json_res "body-choice-auto-with-tools" (fun () ->
      Pr.body
        {
          (request []) with
          tools = [ fn_tool "plain" ];
          tool_choice = Some Po.Auto;
        });
  print_json_res "body-hosted-invalid" (fun () ->
      Pr.body
        {
          (request []) with
          hosted_tools =
            [
              obj
                [
                  ("type", str "image_generation");
                  ("quality", str "ultra");
                ];
            ];
        });
  print_json_res "body-effort-coalesce" (fun () ->
      Pr.body
        (request
           [
             Po.Effort_update (Some "low");
             Po.Effort_update (Some "high");
             Po.User "hi";
             Po.Effort_update None;
             Po.Effort_update (Some "medium");
           ]));
  print_json_res "lower-conversation" (fun () ->
      Pr.lower_conversation full_request);
  (* map_usage *)
  print "usage-none" (show_usage (Pr.map_usage None));
  print "usage-null" (show_usage (Pr.map_usage (Some Message.Null)));
  print "usage-empty" (show_usage (Pr.map_usage (Some (obj []))));
  print "usage-full"
    (show_usage
       (Pr.map_usage
          (Some
             (obj
                [
                  ("input_tokens", int 100);
                  ("output_tokens", int 40);
                  ( "input_tokens_details",
                    obj
                      [
                        ("cached_tokens", int 30);
                        ("cache_write_tokens", int 10);
                      ] );
                  ( "output_tokens_details",
                    obj [ ("reasoning_tokens", int 15) ] );
                  ("total_tokens", int 140);
                  ("cost", float 0.25);
                ]))));
  print "usage-cached-over"
    (show_usage
       (Pr.map_usage
          (Some
             (obj
                [
                  ("input_tokens", int 10);
                  ( "input_tokens_details",
                    obj [ ("cached_tokens", int 30) ] );
                ]))));
  print "usage-copilot"
    (show_usage
       (Pr.map_usage
          (Some
             (obj
                [
                  ("input_tokens", float 5.5);
                  ("output_tokens", float 2.5);
                  ( "copilot_usage",
                    obj [ ("total_nano_aiu", float 2.5e11) ] );
                ]))));
  print "usage-cost-negative"
    (show_usage
       (Pr.map_usage
          (Some
             (obj
                [
                  ("cost", float (-1.0));
                  ( "copilot_usage",
                    obj [ ("total_nano_aiu", float 1e11) ] );
                ]))));
  print "usage-nonobject" (show_usage (Pr.map_usage (Some (str "x"))));
  (* provider_failure direct *)
  let failure label ?raw_payload json fallback =
    match Pr.provider_failure ?raw_payload json fallback with
    | Ok () -> print ("failure-" ^ label) "ok"
    | Error e -> print ("failure-" ^ label) ("error " ^ show_error e)
  in
  failure "nested"
    (obj
       [
         ( "error",
           obj
             [
               ("message", str "boom");
               ("code", str "server_error");
             ] );
       ])
    "fallback";
  failure "top-wins"
    (obj
       [
         ("message", str "top");
         ("code", int 42);
         ("error", obj [ ("message", str "nested") ]);
         ("status", int 500);
       ])
    "fallback";
  failure "string-error" (obj [ ("error", str "plain failure") ]) "fallback";
  failure "empty" (obj []) "fallback";
  failure "bare-error-frame" (obj [ ("type", str "error") ]) "fallback";
  failure "bare-with-status"
    (obj [ ("type", str "error"); ("status_code", int 429) ])
    "fallback";
  failure "raw-payload" ~raw_payload:"{\"error\":{\"code\":\"rate_limit\"}}"
    (obj [ ("error", obj [ ("code", str "rate_limit") ]) ])
    "fallback";
  failure "float-code"
    (obj [ ("message", str "m"); ("code", float 1.5) ])
    "fallback";
  failure "response-error"
    (obj
       [
         ( "response",
           obj
             [
               ( "error",
                 obj
                   [
                     ("message", str "resp boom");
                     ("code", str "invalid_request");
                   ] );
             ] );
       ])
    "fallback";
  (* stream parser sequences *)
  let run_steps label ?(metadata_key = "openai") ?(include_raw = false)
      ?hosted ?(custom_tools = []) payloads =
    let parser =
      Pr.create_parser ~metadata_key ~include_raw ?hosted ~custom_tools ()
    in
    List.iteri
      (fun i payload ->
        print_result
          (label ^ "-" ^ string_of_int i)
          (Pr.step parser payload))
      payloads
  in
  run_steps "text"
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"message","id":"msg_1","phase":"commentary"}}|};
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"Hel"}|};
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"lo"}|};
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":""}|};
      {|{"type":"response.output_text.delta","item_id":"msg_2","delta":"ignored"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"message","id":"msg_1","content":[{"type":"output_text","text":"Hello"}]}}|};
      {|{"type":"response.completed","response":{"id":"resp_1","service_tier":"default","usage":{"input_tokens":10,"output_tokens":5}}}|};
    ];
  run_steps "text-done-no-delta"
    [
      {|{"type":"response.output_item.added","item":{"type":"message","id":"msg_1","phase":"final_answer"}}|};
      {|{"type":"response.output_text.done","item_id":"msg_1","text":"whole"}|};
      {|{"type":"response.output_item.done","item":{"type":"message","id":"msg_1","content":[]}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "message-closes-previous"
    [
      {|{"type":"response.output_item.added","item":{"type":"message","id":"msg_1"}}|};
      {|{"type":"response.output_text.delta","item_id":"msg_1","delta":"one"}|};
      {|{"type":"response.output_item.added","item":{"type":"message","id":"msg_2","phase":"bogus"}}|};
      {|{"type":"response.output_text.delta","item_id":"msg_2","delta":"two"}|};
      {|{"type":"response.output_item.done","item":{"type":"message","id":"msg_2","phase":"final_answer","content":[{"type":"output_text","text":"two"},{"type":"refusal","refusal":"no"}]}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "refusal"
    [
      {|{"type":"response.output_item.added","item":{"type":"message","id":"msg_1"}}|};
      {|{"type":"response.refusal.delta","item_id":"msg_1","delta":"I cannot"}|};
      {|{"type":"response.refusal.done","item_id":"msg_1","refusal":"I cannot help"}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "reasoning"
    [
      {|{"type":"response.output_item.added","item":{"type":"reasoning","id":"rs_1","encrypted_content":"enc"}}|};
      {|{"type":"response.reasoning_summary_text.delta","item_id":"rs_1","delta":"think"}|};
      {|{"type":"response.reasoning_summary_part.added","item_id":"rs_1"}|};
      {|{"type":"response.reasoning_summary_text.done","item_id":"rs_1"}|};
      {|{"type":"response.output_item.done","item":{"type":"reasoning","id":"rs_1","summary":[{"type":"summary_text","text":"think"},{"type":"summary_text","text":"more"}],"encrypted_content":"enc2"}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "reasoning-done-only"
    [
      {|{"type":"response.output_item.done","item":{"type":"reasoning","id":"rs_9","content":[{"type":"reasoning_text","text":"deep"}],"encrypted_content":null}}|};
      {|{"type":"response.incomplete","response":{"incomplete_details":{"reason":"max_output_tokens"}}}|};
    ];
  run_steps "reasoning-conflict"
    [
      {|{"type":"response.output_item.added","item":{"type":"reasoning","id":"rs_1"}}|};
      {|{"type":"response.output_item.added","item":{"type":"reasoning","id":"rs_2"}}|};
    ];
  run_steps "reasoning-duplicate"
    [
      {|{"type":"response.output_item.added","item":{"type":"reasoning","id":"rs_1"}}|};
      {|{"type":"response.output_item.added","item":{"type":"reasoning","id":"rs_1"}}|};
      {|{"type":"response.output_item.done","item":{"type":"reasoning","id":"rs_1","summary":[]}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "function-call"
    [
      {|{"type":"response.output_item.added","output_index":1,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","arguments":"{\"x\""}}|};
      {|{"type":"response.function_call_arguments.delta","item_id":"fc_1","delta":":1}"}|};
      {|{"type":"response.function_call_arguments.done","item_id":"fc_1","arguments":"{\"x\":1}"}|};
      {|{"type":"response.output_item.done","output_index":1,"item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","arguments":"{\"x\":2}"}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "function-call-bad-json"
    [
      {|{"type":"response.output_item.done","item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","arguments":"{bad"}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "function-call-empty-args"
    [
      {|{"type":"response.output_item.done","item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","arguments":"  "}}|};
    ];
  run_steps "function-call-namespace"
    [
      {|{"type":"response.output_item.added","item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","namespace":"ns1","arguments":"{}"}}|};
      {|{"type":"response.completed","response":{"output":[{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","namespace":"ns1","arguments":"{\"y\":2}"}]}}|};
    ];
  run_steps "pending-tool-finish"
    [
      {|{"type":"response.output_item.added","item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","arguments":"{\"x\":1}"}}|};
      {|{"type":"response.output_item.added","item":{"type":"function_call","id":"fc_2","call_id":"call_2","name":"plain","arguments":"{\"x\":2}"}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "arguments-replace"
    [
      {|{"type":"response.output_item.added","item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","arguments":"{\"x\":1}"}}|};
      {|{"type":"response.function_call_arguments.done","item_id":"fc_1","arguments":"{\"y\":2}"}|};
      {|{"type":"response.output_item.done","item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain"}}|};
    ];
  let parser_customs =
    Pr.custom_tools
      [ custom_text_tool "ctext"; custom_options_tool "copts" ]
      [ "text" ]
  in
  run_steps "custom-call" ~custom_tools:parser_customs
    [
      {|{"type":"response.output_item.added","item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"ctext","input":"raw "}}|};
      {|{"type":"response.custom_tool_call_input.delta","item_id":"ctc_1","delta":"text"}|};
      {|{"type":"response.output_item.done","item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"ctext","input":"raw text"}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "custom-call-final-differs" ~custom_tools:parser_customs
    [
      {|{"type":"response.output_item.added","item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"ctext","input":"raw"}}|};
      {|{"type":"response.output_item.done","item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"ctext","input":"different"}}|};
    ];
  run_steps "custom-options-call" ~custom_tools:parser_customs
    [
      {|{"type":"response.output_item.done","item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"copts","input":"// @options: {\"mode\":\"fast\"}\nbody text"}}|};
    ];
  run_steps "custom-unknown-tool"
    [
      {|{"type":"response.output_item.done","item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"mystery","input":"raw"}}|};
    ];
  run_steps "hosted"
    [
      {|{"type":"response.output_item.done","item":{"type":"web_search_call","id":"ws_1","action":{"type":"search","query":"q"}}}|};
      {|{"type":"response.output_item.done","item":{"type":"web_search_preview_call","id":"ws_2"}}|};
      {|{"type":"response.output_item.done","item":{"type":"file_search_call","id":"fs_1","queries":["a","b"]}}|};
      {|{"type":"response.output_item.done","item":{"type":"code_interpreter_call","id":"ci_1","container_id":"cont_1","code":"print(1)"}}|};
      {|{"type":"response.output_item.done","item":{"type":"mcp_call","id":"mcp_1","server_label":"srv","name":"tool","arguments":"{}"}}|};
      {|{"type":"response.output_item.done","item":{"type":"computer_call","id":"cu_1","action":{"type":"click"}}}|};
      {|{"type":"response.output_item.done","item":{"type":"video_read_call","id":"vr_1","file_id":"f1","prompt":"watch"}}|};
      {|{"type":"response.output_item.done","item":{"type":"video_read_call_output","id":"vr_2","call_id":"vr_1"}}|};
      {|{"type":"response.output_item.done","item":{"type":"reasoning_deadline","id":"rd_1","deadline":"soon","reason":"budget"}}|};
      {|{"type":"response.output_item.done","item":{"type":"current_time_reminder","id":"ct_1","current_time":"now"}}|};
      {|{"type":"response.output_item.done","item":{"type":"clock_call","id":"ck_1","call_id":"ck_0"}}|};
      {|{"type":"response.output_item.done","item":{"type":"web_search_call","id":"ws_3","error":{"message":"failed"}}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "hosted-custom-list" ~hosted:[ "x_search_call"; "web_extractor_call" ]
    [
      {|{"type":"response.output_item.done","item":{"type":"x_search_call","id":"xs_1","action":{"query":"q"}}}|};
      {|{"type":"response.output_item.done","item":{"type":"web_extractor_call","id":"we_1","urls":["https://x"],"goal":"read"}}|};
      {|{"type":"response.output_item.done","item":{"type":"web_search_call","id":"ws_1","action":{}}}|};
    ];
  run_steps "hosted-generic" ~metadata_key:"openresponses"
    [
      {|{"type":"response.output_item.done","item":{"type":"image_generation_call","id":"ig_1","result":"aGVsbG8="}}|};
      {|{"type":"response.output_item.done","item":{"type":"web_search_call","id":"ws_1","action":{}}}|};
    ];
  run_steps "image-generation"
    [
      {|{"type":"response.output_item.done","item":{"type":"image_generation_call","id":"ig_1","result":"aGVsbG8=","output_format":"webp"}}|};
      {|{"type":"response.output_item.done","item":{"type":"image_generation_call","id":"ig_2","result":"!!!not-base64!!!"}}|};
    ];
  run_steps "image-generation-malformed"
    [
      {|{"type":"response.output_item.done","item":{"type":"image_generation_call","id":"ig_1","result":42}}|};
    ];
  run_steps "image-generation-error"
    [
      {|{"type":"response.output_item.done","item":{"type":"image_generation_call","id":"ig_1","error":{"message":"nope"}}}|};
      {|{"type":"response.output_item.done","item":{"type":"image_generation_call","id":"ig_2"}}|};
    ];
  run_steps "compaction"
    [
      {|{"type":"response.output_item.done","item":{"type":"compaction","id":"cmp_1","encrypted_content":"secret"}}|};
      {|{"type":"response.output_item.done","item":{"type":"compaction","id":"cmp_1","encrypted_content":"secret"}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "compaction-missing"
    [
      {|{"type":"response.output_item.done","item":{"type":"compaction","id":"cmp_1"}}|};
    ];
  run_steps "finish-reasons"
    [
      {|{"type":"response.incomplete","response":{"incomplete_details":{"reason":"content_filter"}}}|};
    ];
  run_steps "finish-deadline"
    [
      {|{"type":"response.output_item.done","item":{"type":"function_call","id":"fc_1","call_id":"call_1","name":"plain","arguments":"{}"}}|};
      {|{"type":"response.incomplete","response":{"incomplete_details":{"reason":"reasoning_deadline_exceeded"}}}|};
    ];
  run_steps "finish-unknown-reason"
    [
      {|{"type":"response.incomplete","response":{"incomplete_details":{"reason":"mystery"}}}|};
    ];
  run_steps "finish-no-response"
    [ {|{"type":"response.completed"}|} ];
  run_steps "failed"
    [
      {|{"type":"response.failed","response":{"error":{"message":"boom","code":"server_error"}}}|};
    ];
  run_steps "error-event"
    [ {|{"type":"error","error":{"message":"bad","code":"invalid_request"},"status":400}|} ];
  run_steps "error-bare" [ {|{"type":"error"}|} ];
  run_steps "untyped-error"
    [ {|{"error":{"message":"oops","code":"rate_limit"}}|} ];
  run_steps "untyped-ignored"
    [ {|{"error":null}|}; {|{"foo":1}|}; {|{"type":"response.created","response":{"id":"r1"}}|} ];
  run_steps "invalid-json" [ "not json"; ""; "[1,2]" ];
  run_steps "missing-ids"
    [
      {|{"type":"response.output_text.delta","delta":"x"}|};
      {|{"type":"response.output_text.done","text":"x"}|};
      {|{"type":"response.reasoning.delta","delta":"x"}|};
      {|{"type":"response.reasoning_summary_text.done"}|};
      {|{"type":"response.reasoning_summary_part.added"}|};
      {|{"type":"response.function_call_arguments.delta","delta":"x"}|};
      {|{"type":"response.function_call_arguments.done","arguments":"{}"}|};
      {|{"type":"response.custom_tool_call_input.delta","delta":"x"}|};
      {|{"type":"response.refusal.delta","delta":"x"}|};
      {|{"type":"response.refusal.done","item_id":"msg_1"}|};
    ];
  run_steps "minted-ids"
    [
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"message"}}|};
      {|{"type":"response.output_text.delta","item_id":"msg_local1","delta":"hi"}|};
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"message","content":[{"type":"output_text","text":"hi"}]}}|};
      {|{"type":"response.output_item.added","item":{"type":"reasoning"}}|};
      {|{"type":"response.output_item.done","item":{"type":"compaction","encrypted_content":"s"}}|};
      {|{"type":"response.completed","response":{}}|};
    ];
  run_steps "include-raw" ~include_raw:true
    [
      {|{"type":"response.output_item.added","item":{"type":"message","id":"msg_1"}}|};
      "not json";
    ];
  (* parse_sse *)
  print_result "sse-basic"
    (Pr.parse_sse ~metadata_key:"openai"
       "data: {\"type\":\"response.output_item.added\",\"item\":{\"type\":\"message\",\"id\":\"msg_1\"}}\n\ndata: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"hi\"}\n\ndata: {\"type\":\"response.completed\",\"response\":{}}\n\ndata: {\"type\":\"response.output_text.delta\",\"item_id\":\"msg_1\",\"delta\":\"late\"}\n\n");
  print_result "sse-default-key"
    (Pr.parse_sse
       "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"web_search_call\",\"id\":\"ws_1\",\"action\":{}}}\n\n");
  print_result "sse-error"
    (Pr.parse_sse "data: {\"type\":\"error\",\"error\":{\"message\":\"boom\"}}\n\n");
  print_result "sse-empty" (Pr.parse_sse "");
  print_result "sse-done" (Pr.parse_sse "data: [DONE]\n\n");
  print "terminal-types" (String.concat "," Pr.terminal_types)
