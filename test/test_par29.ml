open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("par29: " ^ name)

let () =
  (* cd decode + wording *)
  check "cd null"
    (Tool_cd_classify.Cd.decode
       (Message.Object [ ("path", Message.Null) ])
     = Ok None);
  check "cd empty"
    (Tool_cd_classify.Cd.decode
       (Message.Object [ ("path", Message.String "  ") ])
     = Error "Working directory path must not be empty.");
  check "cd trim"
    (Tool_cd_classify.Cd.decode
       (Message.Object [ ("path", Message.String " /tmp ") ])
     = Ok (Some "/tmp"));
  check "cd not exist"
    (Tool_cd_classify.Cd.not_exist "x"
     = "Working directory does not exist: x");
  check "cd unable"
    (Tool_cd_classify.Cd.unable None
     = "Unable to change working directory to default");
  (* classify decode normalization *)
  let payload =
    match
      Tool_cd_classify.Classify.decode
        (Message.Object
           [
             ("input", Message.String "hello");
             ( "questions",
               Message.Array
                 [
                   Message.Object
                     [
                       ("type", Message.String "choice");
                       ("name", Message.String "rating");
                       ("instructions", Message.String "Rate it");
                       ( "choices",
                         Message.Array
                           [
                             Message.Object [ ("value", Message.Int 1) ];
                             Message.Object [ ("value", Message.Int 5) ];
                           ] );
                     ];
                 ] );
           ])
    with
    | Ok payload -> payload
    | Error e -> failwith e
  in
  (match payload with
  | Message.Object fields ->
      check "classify text part"
        (List.assoc_opt "input" fields
         = Some
             (Message.Array
                [
                  Message.Object
                    [
                      ("type", Message.String "text");
                      ("text", Message.String "hello");
                    ];
                ]));
      (match List.assoc_opt "questions" fields with
      | Some (Message.Array [ Message.Object q ]) -> (
          match List.assoc_opt "choices" q with
          | Some (Message.Array [ Message.Object c; _ ]) ->
              check "numeric choice stringified"
                (List.assoc_opt "value" c = Some (Message.String "1"))
          | _ -> failwith "choices shape")
      | _ -> failwith "questions shape")
  | _ -> failwith "payload shape");
  check "classify bad question"
    (match
       Tool_cd_classify.Classify.decode
         (Message.Object
            [
              ("input", Message.String "x");
              ("questions", Message.Array [ Message.Object [] ]);
            ])
     with
    | Error message ->
        message = Tool_cd_classify.Classify.question_message
    | Ok _ -> false);
  check "classify object input json part"
    (match
       Tool_cd_classify.Classify.decode
         (Message.Object
            [
              ("input", Message.Object [ ("a", Message.Int 1) ]);
              ( "questions",
                Message.Array
                  [
                    Message.Object
                      [
                        ("type", Message.String "predicate");
                        ("name", Message.String "bug");
                        ("instructions", Message.String "Is a bug.");
                      ];
                  ] );
            ])
     with
    | Ok (Message.Object fields) -> (
        match List.assoc_opt "input" fields with
        | Some
            (Message.Array
               [ Message.Object [ ("type", Message.String "json"); _ ] ]) ->
            true
        | _ -> false)
    | _ -> false);
  (* answer lines *)
  check "line predicate"
    (Tool_cd_classify.Classify.line
       (Message.Object
          [
            ("type", Message.String "predicate");
            ("name", Message.String "bug");
            ("probability", Message.Float 0.94);
          ])
     = "bug: true 0.94");
  check "line choice close"
    (Tool_cd_classify.Classify.line
       (Message.Object
          [
            ("type", Message.String "choice");
            ("name", Message.String "area");
            ("choice", Message.String "payments");
            ( "probabilities",
              Message.Array
                [
                  Message.Object
                    [
                      ("value", Message.String "payments");
                      ("probability", Message.Float 0.94);
                    ];
                  Message.Object
                    [
                      ("value", Message.String "ui");
                      ("probability", Message.Float 0.31);
                    ];
                ] );
            ("confidence", Message.Float 0.94);
          ])
     = "area: payments 0.94 (ui 0.31)");
  check "line error"
    (Tool_cd_classify.Classify.line
       (Message.Object
          [
            ("type", Message.String "error");
            ("name", Message.String "x");
            ("reason", Message.String "refusal");
          ])
     = "x: error refusal");
  (* registry + gating *)
  check "registry has cd/classify"
    (List.mem "cd" Tool_loop.names && List.mem "classify" Tool_loop.names);
  let names tools =
    List.map (fun (t : Provider_openai.tool) -> t.name) tools
  in
  check "gated off by default"
    (let direct =
       names
         (Runner_provider.model_tools ~execute_denied:true ())
     in
     not (List.mem "cd" direct) && not (List.mem "classify" direct));
  check "gated on"
    (let direct =
       names
         (Runner_provider.model_tools ~execute_denied:true ~machines:true
            ~decision:true ())
     in
     List.mem "cd" direct && List.mem "classify" direct);
  (* schemas present *)
  check "input schemas"
    (List.mem_assoc "cd" Runner_provider.tool_schemas
     && List.mem_assoc "classify" Runner_provider.tool_schemas);
  check "output schemas"
    (List.mem_assoc "cd" Runner_provider.tool_output_schemas
     && List.mem_assoc "classify" Runner_provider.tool_output_schemas
     && List.mem_assoc "read" Runner_provider.tool_output_schemas
     && List.mem_assoc "shell" Runner_provider.tool_output_schemas);
  (* dispatch without host settles with original wording *)
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test" ()
  in
  (match
     (Tool_loop.execute_call context
        (Tool_loop.call ~id:"1" ~name:"classify"
           (Message.Object
              [
                ("input", Message.String "x");
                ( "questions",
                  Message.Array
                    [
                      Message.Object
                        [
                          ("type", Message.String "predicate");
                          ("name", Message.String "bug");
                          ("instructions", Message.String "Is a bug.");
                        ];
                    ] );
              ])))
       .outcome
   with
  | Tool_loop.Failed error ->
      check "classify no model wording"
        (error.message = "No decision model is available.")
  | _ -> failwith "classify should fail without host");
  print_endline "test_par29 ok"
