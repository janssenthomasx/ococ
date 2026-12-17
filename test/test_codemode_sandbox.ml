(* codemode sandbox: BM25 search ranking, tool-schema signature
   generation, agents handler semantics, async jobs *)
open Ocaml_opencode_lib

let obj fields = Message.Object fields
let str s = Message.String s

let paths_of result =
  match result with
  | Message.Object fields -> (
      match List.assoc_opt "items" fields with
      | Some (Message.Array items) ->
          List.filter_map
            (function
              | Message.Object item -> (
                  match List.assoc_opt "path" item with
                  | Some (Message.String path) -> Some path
                  | _ -> None)
              | _ -> None)
            items
      | _ -> [])
  | _ -> []

let () =
  (* ---- signature generation (tool-schema.ts) ---- *)
  let read_schema =
    obj
      [
        ("type", str "object");
        ( "properties",
          obj
            [
              ( "path",
                obj
                  [
                    ("type", str "string");
                    ("description", str "File or directory to read");
                  ] );
              ( "offset",
                obj
                  [
                    ("type", str "integer");
                    ("description", str "1-based line offset");
                  ] );
            ] );
        ("required", Message.Array [ str "path" ]);
        ("additionalProperties", Message.Bool false);
      ]
  in
  let signature =
    Codemode_schema.signature ~path:"read" ~freeform:false
      ~input:read_schema ~output:(Some (obj [ ("type", str "string") ]))
  in
  assert (
    signature
    = "tools.read({\n\
      \  /** File or directory to read */\n\
      \  path: string,\n\
      \  /** 1-based line offset. @integer */\n\
      \  offset?: number,\n\
       }): Promise<string>");
  (* freeform single required string *)
  let patch_schema =
    obj
      [
        ("type", str "object");
        ( "properties",
          obj
            [
              ( "patchText",
                obj
                  [
                    ("type", str "string");
                    ("description", str "The full patch text");
                  ] );
            ] );
        ("required", Message.Array [ str "patchText" ]);
      ]
  in
  assert (
    Codemode_schema.signature ~path:"patch" ~freeform:true
      ~input:patch_schema ~output:None
    = "tools.patch(/** The full patch text */ patchText: string): \
       Promise<void>");
  (* enum / union / array / record / empty *)
  assert (
    Codemode_schema.to_typescript
      (obj [ ("enum", Message.Array [ str "a"; str "b" ]) ])
    = "\"a\" | \"b\"");
  assert (
    Codemode_schema.to_typescript
      (obj
         [
           ( "anyOf",
             Message.Array
               [
                 obj [ ("type", str "string") ];
                 obj [ ("type", str "null") ];
               ] );
         ])
    = "string | null");
  assert (
    Codemode_schema.to_typescript
      (obj
         [
           ("type", str "array");
           ("items", obj [ ("type", str "integer") ]);
         ])
    = "Array<number>");
  assert (
    Codemode_schema.to_typescript
      (obj
         [
           ("type", str "object");
           ("additionalProperties", obj [ ("type", str "boolean") ]);
         ])
    = "{ [key: string]: boolean }");
  assert (Codemode_schema.is_empty_input (obj [ ("type", str "object") ]));
  assert (
    Codemode_schema.signature ~path:"ping" ~freeform:false
      ~input:(obj [ ("type", str "object") ]) ~output:None
    = "tools.ping(): Promise<void>");
  (* $defs ref *)
  assert (
    Codemode_schema.to_typescript
      (obj
         [
           ("$ref", str "#/$defs/item");
           ( "$defs",
             obj
               [
                 ( "item",
                   obj
                     [
                       ("type", str "object");
                       ( "properties",
                         obj [ ("id", obj [ ("type", str "string") ]) ] );
                       ("required", Message.Array [ str "id" ]);
                     ] );
               ] );
         ])
    = "{ id: string }");
  (* doc tags *)
  let tagged =
    Codemode_schema.to_typescript ~pretty:true
      (obj
         [
           ("type", str "object");
           ( "properties",
             obj
               [
                 ( "limit",
                   obj
                     [
                       ("type", str "integer");
                       ("minimum", Message.Int 1);
                       ("default", Message.Int 10);
                     ] );
               ] );
         ])
  in
  assert (String.length tagged > 0);
  let contains haystack needle =
    let rec go i =
      i + String.length needle <= String.length haystack
      && (String.sub haystack i (String.length needle) = needle || go (i + 1))
    in
    go 0
  in
  assert (contains tagged "@integer");
  assert (contains tagged "@minimum 1");
  assert (contains tagged "@default 10");

  (* ---- BM25 search ranking ---- *)
  let entries =
    [
      Codemode_exec.entry ~path:"github.list_issues"
        ~description:"List issues in a repository" ();
      Codemode_exec.entry ~path:"github.list_issue_comments"
        ~description:"List comments on an issue" ();
      Codemode_exec.entry ~path:"github.get_issue"
        ~description:"Get a single issue by number"
        ~parameters:[ "issue_number" ] ();
      Codemode_exec.entry ~path:"terminal.create"
        ~description:"Create a terminal session" ();
      Codemode_exec.entry ~path:"users.list_users"
        ~description:"List users" ();
      Codemode_exec.entry ~path:"users.list_user_groups"
        ~description:"List user groups" ();
    ]
  in
  (* brevity: list_users beats list_user_groups for "users" *)
  (match paths_of (Codemode_exec.search entries (str "users")) with
  | first :: _ -> assert (first = "tools.users.list_users")
  | [] -> assert false);
  (* stem: "issues" matches issue *)
  assert (
    paths_of (Codemode_exec.search entries (str "issues")) <> []);
  (* prefix: term -> terminal *)
  (match paths_of (Codemode_exec.search entries (str "term")) with
  | first :: _ -> assert (first = "tools.terminal.create")
  | [] -> assert false);
  (* parameter names are searchable at low weight *)
  assert (
    List.mem "tools.github.get_issue"
      (paths_of (Codemode_exec.search entries (str "issue_number"))));
  (* empty query sorts by path *)
  (match
     paths_of
       (Codemode_exec.search entries
          (obj [ ("namespace", str "github") ]))
   with
  | [ a; b; c ] ->
      assert (a = "tools.github.get_issue");
      assert (b = "tools.github.list_issue_comments");
      assert (c = "tools.github.list_issues")
  | _ -> assert false);
  (* exact expression lookup *)
  (match paths_of (Codemode_exec.search entries (str "tools.github.get_issue")) with
  | [ only ] -> assert (only = "tools.github.get_issue")
  | _ -> assert false);
  (* unknown tool suggestion + namespace disjunction *)
  let miss = Codemode_exec.unknown_tool entries "github.get_issu" in
  assert (miss.kind = "UnknownTool");
  assert (contains miss.message "tools.github.get_issue");
  let ns_miss = Codemode_exec.unknown_tool entries "github" in
  assert (contains ns_miss.message "it is a namespace. Did you mean");
  assert (contains ns_miss.message " or tools.");

  (* ---- agents handler ---- *)
  let attempts = ref 0 in
  let ops =
    {
      Codemode_exec.agent_turn =
        (fun input ->
          incr attempts;
          if !attempts < 2 then
            Error (Codemode_exec.call_error "flaky")
          else Ok (str ("done:" ^ input.prompt)));
      llm_turn =
        (fun input ->
          match input.output with
          | Some _ -> Ok (str "{\"value\": 42}")
          | None -> Ok (str ("llm:" ^ input.prompt)));
      start_worker =
        (fun _ ->
          Ok
            ( "w1",
              {
                Codemode_exec.ask =
                  (fun input -> Ok (str ("answer:" ^ input.message)));
                jobs = (fun () -> Ok (Message.Array []));
                stop = (fun () -> Ok Message.Null);
                close = (fun () -> ());
              } ));
    }
  in
  let agents = Codemode_exec.agents_handler_of_ops ops in
  (* retries: first attempt fails, second succeeds *)
  (match agents.agent [ str "task"; obj [ ("retries", Message.Int 1) ] ] with
  | Ok (Message.String text) -> assert (text = "done:task")
  | _ -> assert false);
  (* invalid options wording *)
  (match agents.agent [ str "task"; obj [ ("bogus", str "x") ] ] with
  | Error message ->
      assert (contains message "agent() options are invalid (valid options:")
  | Ok _ -> assert false);
  (match agents.llm [ str "  " ] with
  | Error message ->
      assert (
        message = "llm(prompt, options?) needs a non-empty prompt string.")
  | Ok _ -> assert false);
  (* schema wrap + check + unwrap *)
  (match
     agents.llm
       [
         str "count";
         obj [ ("schema", obj [ ("type", str "integer") ]) ];
       ]
   with
  | Ok (Message.Int 42) -> ()
  | _ -> assert false);
  (* worker lifecycle *)
  (match agents.agent_start [ obj [] ] with
  | Ok _ -> ()
  | Error message -> failwith message);
  (match
     agents.worker "ask" [ str "w1"; str "hello"; obj [] ]
   with
  | Ok (Message.String text) -> assert (text = "answer:hello")
  | _ -> assert false);
  ignore (agents.worker "close" [ str "w1" ]);
  (match agents.worker "ask" [ str "w1"; str "again"; obj [] ] with
  | Error message -> assert (message = "Worker w1 is closed.")
  | Ok _ -> assert false);
  (* limit circuit breaker *)
  let limited =
    Codemode_exec.agents_handler_of_ops
      {
        ops with
        llm_turn =
          (fun _ ->
            Error
              (Codemode_exec.call_error ~limit:true "usage limit reached"));
      }
  in
  (match limited.llm [ str "x" ] with
  | Error message -> assert (message = "usage limit reached")
  | Ok _ -> assert false);
  (match limited.agent [ str "y" ] with
  | Error message ->
      assert (
        message
        = "agent() was not started: an earlier call hit a limit (usage \
           limit reached).")
  | Ok _ -> assert false);

  (* ---- async jobs ---- *)
  let handler =
    {
      Codemode_exec.call_tool =
        (fun path _ ->
          if path = "github.get_issue" then Thread.delay 0.4;
          Ok Message.Null);
      agents = Some agents;
    }
  in
  let host = Codemode_exec.spawn ~entries ~handler () in
  let full_mode = { Codemode.plain_mode with full = true } in
  (* background returns at once with started text; wait collects *)
  (match
     Codemode_exec.execute_tool host ~session_id:"ses_job" ~mode:full_mode
       (obj
          [
            ("code", str "let x = 11 in return x");
            ("background", Message.Bool true);
          ])
   with
  | Ok (text, Some job_id, _) ->
      assert (text = Codemode_exec.started_text ~wait:false job_id);
      assert (contains job_id "cm_");
      (match Codemode_exec.wait_job job_id with
      | Some (Codemode_exec.Success { value; _ }) ->
          assert (value = Message.Int 11)
      | _ -> assert false);
      assert (Codemode_exec.job_status job_id = Some "completed")
  | _ -> assert false);
  (* timeout moves a slow script to the background *)
  (match
     Codemode_exec.execute_tool host ~session_id:"ses_job" ~mode:full_mode
       (obj
          [
            ( "code",
              str
                "let a = tools.github.get_issue {|{}|} in return 3" );
            ("timeout", Message.Int 50);
          ])
   with
  | Ok (text, Some job_id, _) ->
      assert (contains text "moved to the background");
      (match Codemode_exec.wait_job job_id with
      | Some (Codemode_exec.Success { value; _ }) ->
          assert (value = Message.Int 3)
      | _ -> assert false)
  | Ok (text, None, _) -> failwith ("expected background move, got: " ^ text)
  | Error message -> failwith message);
  (* notice shape *)
  let description, text, _metadata =
    Codemode_exec.notice ~id:"cm_abc" ~status:"completed" ~output:"done" ()
  in
  assert (description = "Script");
  assert (
    text
    = "<background-result kind=\"codemode\" id=\"cm_abc\" \
       state=\"completed\">\ndone\n</background-result>");
  assert (Codemode_exec.notice_id "cmr_xyz" = "msg_xyz");
  Codemode_exec.shutdown host;
  print_endline "test_codemode_sandbox ok"
