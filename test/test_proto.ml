open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("proto: " ^ name)

let reasoning_text payloads =
  let parser = Provider_openai.create_parser () in
  List.concat_map
    (fun payload ->
      match Provider_openai.step parser payload with
      | Ok events ->
          List.filter_map
            (function
              | Turn.Reasoning_delta { text; _ } -> Some text | _ -> None)
            events
      | Error error -> failwith error.message)
    payloads
  |> String.concat ""

let chunk delta =
  Printf.sprintf
    {|{"choices":[{"index":0,"delta":%s,"finish_reason":null}]}|} delta

let () =
  (* Scalar reasoning_content + identical reasoning field: once. *)
  check "scalar dedupe"
    (reasoning_text
       [ chunk {|{"reasoning_content":"Clarifying. ","reasoning":"Clarifying. "}|} ]
     = "Clarifying. ");
  (* reasoning_details reasoning.text wins over scalar duplicate. *)
  check "details win"
    (reasoning_text
       [
         chunk
           {|{"reasoning_content":"Clarifying.","reasoning_details":[{"type":"reasoning.text","text":"Clarifying."}]}|};
       ]
     = "Clarifying.");
  (* Kimi bare summary hidden when scalar reasoning observed. *)
  check "kimi summary hidden"
    (reasoning_text
       [
         chunk
           {|{"reasoning_content":"Full thinking.","reasoning_details":[{"type":"summary","summary":"Full thinking."}]}|};
       ]
     = "Full thinking.");
  (* Bare summary alone still shows. *)
  check "summary alone"
    (reasoning_text
       [ chunk {|{"reasoning_details":[{"type":"summary","summary":"Only."}]}|} ]
     = "Only.");
  (* Catalog instructions initial render is non-empty (the delta the
     first primary request must carry). *)
  let entries =
    Codemode_exec.registry_entries ~mode:Codemode.plain_mode
      ~input_schemas:[]
      ~gates:
        {
          Tool_namespace.machines = false;
          automations = true;
          artifacts = false;
          session_search = false;
        }
      ~image:true ~video:true ()
  in
  let inventory = Codemode_exec.catalog_inventory entries in
  let source = Codemode.instructions_source (Some inventory) in
  let observed = Instructions.read_sources [ source ] in
  let admission = Instructions.diff_sources observed (Some []) in
  let delta =
    List.map
      (fun (key, change) ->
        ( key,
          match change with
          | `Removed -> None
          | `Hash hash -> List.assoc_opt hash admission.blobs ))
      admission.delta
  in
  let text = Instructions.render_update_sources [ source ] [] delta in
  check "catalog initial non-empty" (String.length text > 100);
  (* Request kind plumbing: title/generate keep provider default. *)
  let credentials = Credential.create_store () in
  let config =
    Runner_provider.create ~catalog:[] ~credentials
      ~getenv:(fun _ -> None) ~tools:[] ~request_kind:"title" ()
  in
  check "title kind" (config.request_kind = "title");
  check "title no tools" (config.tools = []);
  print_endline "test_proto ok"
