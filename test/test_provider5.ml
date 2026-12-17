open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("provider5: " ^ name)

let field name json = Provider_openai.field name json
let str s = Message.String s

let () =
  (* responses_native parsing: overlay wins, persistent requested *)
  let settings =
    Some
      (Json.Object
         [
           ("reasoningMode", Json.String "pro");
           ( "contextManagement",
             Json.Array
               [
                 Json.Object
                   [
                     ("type", Json.String "compaction");
                     ("compactThreshold", Json.Number "200000");
                   ];
               ] );
           ( "experimental",
             Json.Object
               [
                 ( "persistentReasoning",
                   Json.Object [ ("deadline", Json.String "2027-01-01") ] );
               ] );
         ])
  in
  let native = Provider3_wire.responses_native settings None in
  check "native mode" (native.reasoning_mode = Some "pro");
  check "native cm" (native.context_management = [ Some 200000 ]);
  check "native persistent" native.persistent_requested;
  check "native deadline" (native.persistent_deadline = Some "2027-01-01");
  check "body mode"
    (Provider3_wire.body_reasoning_mode
       (Some
          (Json.Object
             [
               ( "reasoning",
                 Json.Object [ ("mode", Json.String "pro") ] );
             ]))
     = Some "pro");
  (* effort_plan gating: gpt-6 markers stripped under each gate *)
  let model : Message.model_ref =
    { id = "gpt-6"; providerID = "openai"; variant = Some "high" }
  in
  let history =
    [
      Message.ModelSelected
        {
          base = Message.base ();
          model;
          previous = Some { model with variant = Some "low" };
        };
    ]
  in
  let plan ?context_management ?reasoning_mode ?body_reasoning_mode
      ?persistent_reasoning () =
    Provider3_wire.effort_plan ~protocol:Effort_updates.Openai_responses
      ~model_id:"gpt-6" ?context_management ?reasoning_mode
      ?body_reasoning_mode ?persistent_reasoning
      ~current:(Some "high") history model
  in
  check "plan baseline keeps" (fst (plan ()));
  check "plan cm strips"
    (not (fst (plan ~context_management:(Message.Array []) ())));
  check "plan pro strips" (not (fst (plan ~reasoning_mode:"pro" ())));
  check "plan body pro strips"
    (not (fst (plan ~body_reasoning_mode:"pro" ())));
  check "plan persistent strips"
    (not (fst (plan ~persistent_reasoning:true ())));
  (* persistent body: no effort, experimental deadline, clock tool *)
  let request =
    {
      (Provider_responses.default_request ~provider:"openai" ~model:"gpt-6"
         [ Provider_openai.User "hi" ])
      with
      Provider_responses.persistent_deadline = Some "2027-01-01";
      reasoning_mode = Some "pro";
      context_management = [ Some 200000 ];
      options =
        {
          Provider_responses.default_options with
          reasoning_effort = Some "high";
        };
    }
  in
  let body = Provider_responses.body request in
  (match field "reasoning" body with
   | Some reasoning ->
       check "persistent no effort" (field "effort" reasoning = None);
       check "persistent mode" (field "mode" reasoning = Some (str "pro"));
       (match field "experimental" reasoning with
        | Some experimental -> (
            match field "persistent" experimental with
            | Some persistent ->
                check "persistent deadline wire"
                  (field "deadline" persistent = Some (str "2027-01-01"))
            | None -> check "persistent present" false)
        | None -> check "experimental present" false)
   | None -> check "reasoning present" false);
  (match field "tools" body with
   | Some (Message.Array tools) ->
       check "clock tool"
         (List.exists
            (fun tool -> field "type" tool = Some (str "clock"))
            tools)
   | _ -> check "tools present" false);
  (match field "context_management" body with
   | Some (Message.Array [ entry ]) ->
       check "cm threshold"
         (field "compact_threshold" entry = Some (Message.Int 200000))
   | _ -> check "cm present" false);
  (* catalog instructions state: initial then unchanged delta empty *)
  let inventory =
    Codemode_exec.catalog_inventory
      (Codemode_exec.registry_entries ~input_schemas:[] ())
  in
  let source = Codemode.instructions_source (Some inventory) in
  let observed = Instructions.read_sources [ source ] in
  let admission = Instructions.diff_sources observed (Some []) in
  check "catalog initial delta" (admission.delta <> []);
  let values =
    List.map
      (fun (key, change) ->
        ( key,
          match change with
          | `Hash hash -> List.assoc hash admission.blobs
          | `Removed -> Json.Null ))
      admission.delta
  in
  let text =
    Instructions.render_update_sources [ source ] []
      (List.map (fun (k, v) -> (k, Some v)) values)
  in
  check "catalog initial text" (String.length text > 0);
  let hashes =
    List.map
      (fun (key, value) -> (key, Instructions.instruction_hash value))
      values
  in
  let admission2 = Instructions.diff_sources observed (Some hashes) in
  check "catalog unchanged no delta" (admission2.delta = []);
  print_endline "test_provider5 ok"
