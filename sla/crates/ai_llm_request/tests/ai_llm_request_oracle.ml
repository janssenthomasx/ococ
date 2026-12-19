(* Differential oracle for the ai_llm_request crate: canonical
   lines from the OCaml original (lib/ai_llm_request.ml +
   lib/json.ml). Json values print with Json.to_string. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let j = Json.to_string

let tool name description input_schema async_ : Ai_llm_request.tool_entry =
  Ai_llm_request.Tool { name; description; input_schema; async_ }

let entries =
  [
    tool "read" "Read a file" (Json.Object []) None;
    tool "write" "" (Json.Object [ ("type", Json.String "object") ]) (Some true);
    tool "x" "y" Json.Null (Some false);
    Ai_llm_request.Namespace
      {
        name = "fs";
        description = Some "filesystem";
        tools = [ tool "read" "r" (Json.Object []) None ];
      };
    Ai_llm_request.Namespace { name = "empty"; description = None; tools = [] };
    Ai_llm_request.Namespace
      {
        name = "outer";
        description = Some "";
        tools =
          [
            Ai_llm_request.Namespace
              {
                name = "inner";
                description = None;
                tools = [ tool "deep" "d" (Json.Array [ Json.Number "1" ]) None ];
              };
          ];
      };
  ]

let json_inputs =
  [
    Json.Object
      [
        ("type", Json.String "tool");
        ("name", Json.String "a");
        ("description", Json.String "b");
        ("inputSchema", Json.Object [ ("k", Json.Bool true) ]);
        ("async", Json.Bool false);
      ];
    Json.Object [ ("name", Json.String "only") ];
    Json.Object [];
    Json.String "nope";
    Json.Array [];
    Json.Null;
    Json.Object
      [
        ("type", Json.String "namespace");
        ("name", Json.String "ns");
        ("tools", Json.Array [ Json.Object [ ("name", Json.String "t1") ]; Json.Number "3" ]);
      ];
    Json.Object [ ("type", Json.String "namespace") ];
    Json.Object
      [
        ("type", Json.String "Namespace");
        ("name", Json.String "cap");
        ("description", Json.Number "9");
        ("async", Json.String "yes");
      ];
    Json.Object
      [
        ("type", Json.Number "1");
        ("name", Json.Bool true);
        ("inputSchema", Json.String "raw");
      ];
    Json.Object
      [
        ("type", Json.String "namespace");
        ("description", Json.String "d");
        ("tools", Json.Object []);
      ];
    Json.Object
      [
        ("name", Json.String "first");
        ("name", Json.String "second");
        ("type", Json.String "namespace");
        ("type", Json.String "tool");
      ];
  ]

let dump_entry e = j (Ai_llm_request.tool_entry_to_json e)

let dump_message (m : Ai_llm_request.message) =
  m.role ^ ":" ^ String.concat "," (List.map j m.content)

let dump_request (r : Ai_llm_request.request) =
  Printf.sprintf
    "model=%s provider=%s kind=%s system=[%s] messages=[%s] tools=[%s] \
     choice=%s max=%s temp=%s native=%s http=%s mopts=%s mcompat=%s"
    r.model_id r.provider r.kind
    (String.concat "," (List.map j r.system))
    (String.concat ";" (List.map dump_message r.messages))
    (String.concat "," (List.map dump_entry r.tools))
    (match r.tool_choice with
     | None -> "none"
     | Some c -> j (Ai_llm_request.tool_choice_to_json c))
    (match r.max_tokens with None -> "none" | Some n -> string_of_int n)
    (match r.temperature with
     | None -> "none"
     | Some f -> Int64.to_string (Int64.bits_of_float f))
    (match r.native with None -> "none" | Some v -> j v)
    (match r.http with None -> "none" | Some v -> j v)
    (match r.model_options with None -> "none" | Some v -> j v)
    (match r.model_compatibility with None -> "none" | Some v -> j v)

let () =
  List.iteri
    (fun i e -> Printf.printf "TE%d %s\n" i (esc (dump_entry e)))
    entries;
  List.iteri
    (fun i v ->
      Printf.printf "OF%d %s\n" i
        (esc (dump_entry (Ai_llm_request.tool_entry_of_json v))))
    json_inputs;
  Printf.printf "GF %s\n"
    (String.concat "," Ai_llm_request.generation_option_fields);
  List.iteri
    (fun i s ->
      match Ai_llm_request.tool_choice_of_string s with
      | Ok c -> Printf.printf "TC%d ok %s\n" i (j (Ai_llm_request.tool_choice_to_json c))
      | Error e -> Printf.printf "TC%d err %s\n" i (esc e))
    [
      "auto";
      "none";
      "required";
      "read";
      "";
      "Auto";
      "a\"b";
      "back\\slash";
      "tab\there";
      "nl\nhere";
      "ctl\x01\x1f\x7f";
      "utf8-\xc3\xa9";
    ];
  Printf.printf "TN %s\n"
    (j (Ai_llm_request.tool_choice_to_json (Ai_llm_request.Tool_named "search")));
  List.iteri
    (fun i (rt, v) ->
      Printf.printf "TR%d %s\n" i
        (esc (j (Ai_llm_request.tool_result_value ?result_type:rt v))))
    [
      (None, Json.String "hello");
      (None, Json.Number "42");
      (None, Json.Object []);
      (None, Json.Null);
      (Some "json", Json.String "hello");
      (Some "text", Json.Number "1");
      (Some "", Json.Bool true);
    ];
  Printf.printf "TP %s\n"
    (esc
       (j
          (Ai_llm_request.tool_result_part ~id:"c1" ~name:"read" (Json.String "out"))));
  Printf.printf "TP2 %s\n"
    (esc
       (j
          (Ai_llm_request.tool_result_part ~id:"c2" ~name:"run"
             ~result_type:"error" (Json.Array []))));
  Printf.printf "TX1 %s\n" (esc (j (Ai_llm_request.text_part "hi")));
  Printf.printf "TX2 %s\n"
    (esc (j (Ai_llm_request.text_part ~cache:"ephemeral" "hi")));
  Printf.printf "TX3 %s\n" (esc (j (Ai_llm_request.text_part ~cache:"" "")));
  Printf.printf "MU %s\n" (esc (dump_message (Ai_llm_request.user_message "hello")));
  Printf.printf "MA %s\n"
    (esc (dump_message (Ai_llm_request.assistant_message "hi there")));
  Printf.printf "MS %s\n"
    (esc
       (dump_message
          (Ai_llm_request.system_message [ Ai_llm_request.text_part "sys" ])));
  Printf.printf "MT %s\n" (esc (dump_message (Ai_llm_request.tool_message [])));
  Printf.printf "R1 %s\n"
    (esc
       (dump_request
          (Ai_llm_request.make_request ~model_id:"m1" ~provider:"p1" ())));
  Printf.printf "R2 %s\n"
    (esc
       (dump_request
          (Ai_llm_request.make_request ~model_id:"m2" ~provider:"p2"
             ~system:"be nice" ~prompt:"do it"
             ~messages:[ Ai_llm_request.assistant_message "prev" ]
             ~tools:entries ~tool_choice:Ai_llm_request.Required
             ~max_tokens:100 ~temperature:0.7
             ~native:(Json.Object [ ("x", Json.Number "1") ])
             ~http:(Json.Bool true)
             ~model_options:(Json.String "mo")
             ~model_compatibility:(Json.Null) ())));
  Printf.printf "R3 %s\n"
    (esc
       (dump_request
          (Ai_llm_request.make_request ~model_id:"" ~provider:"" ~prompt:""
             ~temperature:(-1.5) ~max_tokens:0 ())));
  Printf.printf "R4 %s\n"
    (esc
       (dump_request
          (Ai_llm_request.make_request ~model_id:"m4" ~provider:"p4"
             ~system:"" ~tool_choice:(Ai_llm_request.Tool_named "read") ())))
