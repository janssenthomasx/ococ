open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core20: " ^ name)

let contains haystack needle =
  let len = String.length needle in
  let rec go i =
    i + len <= String.length haystack
    && (String.sub haystack i len = needle || go (i + 1))
  in
  go 0

(* ---------- reference-instructions.test.ts ---------- *)
let reference name description : Reference.info =
  {
    Reference.name;
    path = "/" ^ name;
    description;
    hidden = None;
    source =
      Reference.Local { path = "/" ^ name; description; hidden = None };
  }

let initial_text references =
  let source = Instructions.reference_guidance_source references in
  match source.Instructions.read () with
  | Instructions.Observed_removed -> ""
  | Instructions.Observed_unavailable -> failwith "unavailable"
  | Instructions.Observed_value value ->
      Option.value (source.Instructions.initial value) ~default:""

let () =
  let text =
    initial_text
      [ reference "docs" (Some "Use for product documentation") ]
  in
  check "reference listed" (contains text "<available_references>");
  check "reference name" (contains text "<name>docs</name>");
  check "reference path" (contains text "<path>/docs</path>");
  check "reference description"
    (contains text "<description>Use for product documentation</description>");
  check "reference empty omitted" (initial_text [] = "");
  check "reference no description omitted"
    (initial_text [ reference "docs" None ] = "");
  (* added, changed, and removed in one delta *)
  let before =
    Instructions.reference_summaries
      [
        reference "docs" (Some "Use for product documentation");
        reference "legacy" (Some "Use for old code");
      ]
  in
  let after =
    Instructions.reference_summaries
      [
        reference "docs" (Some "Use for API documentation");
        reference "examples" (Some "Use for examples");
      ]
  in
  check "reference delta"
    (Instructions.render_reference_update before after
    = String.concat "\n"
        [
          "New project references are available in addition to those previously listed:";
          "  <reference>";
          "    <name>examples</name>";
          "    <path>/examples</path>";
          "    <description>Use for examples</description>";
          "  </reference>";
          "The following project references have changed. Each entry replaces the previously listed reference with the same name:";
          "  <reference>";
          "    <name>docs</name>";
          "    <path>/docs</path>";
          "    <description>Use for API documentation</description>";
          "  </reference>";
          "The following project references are no longer available and must not be used: legacy.";
        ])

(* ---------- plugin/provider-nvidia.test.ts ---------- *)
let provider id package base_url headers : Models_catalog.provider_info =
  {
    Models_catalog.id;
    canonical = None;
    integration_id = None;
    name = id;
    activation = Models_catalog.Enabled;
    package;
    settings =
      Some (Json.Object [ ("baseURL", Json.String base_url) ]);
    headers;
    body = None;
    identity = None;
  }

let () =
  check "nvidia registered"
    (List.exists
       (fun (rule : Provider_plugins.Attribution.rule) ->
         rule.id = "opencode.provider.nvidia")
       Provider_plugins.Attribution.rules);
  let nvidia =
    provider "nvidia" "@opencode/ai/providers/openai-compatible"
      "https://integrate.api.nvidia.com/v1"
      (Some [ ("Existing", "value") ])
  in
  let openrouter =
    provider "openrouter" "@opencode/ai/providers/openai-compatible"
      "https://openrouter.ai/api/v1" None
  in
  let applied =
    Provider_plugins.Attribution.apply
      Provider_plugins.Attribution.nvidia [ nvidia; openrouter ]
  in
  check "nvidia headers"
    ((List.nth applied 0).Models_catalog.headers
    = Some
        [
          ("Existing", "value");
          ("HTTP-Referer", "https://opencode.ai/");
          ("X-Title", "opencode");
          ("X-BILLING-INVOKE-ORIGIN", "OpenCode");
        ]);
  check "openrouter untouched"
    ((List.nth applied 1).Models_catalog.headers = None);
  (* explicit billing origin preserved *)
  let custom =
    provider "nvidia" "@opencode/ai/providers/openai-compatible"
      "https://integrate.api.nvidia.com/v1"
      (Some [ ("X-BILLING-INVOKE-ORIGIN", "CustomOrigin") ])
  in
  let applied =
    Provider_plugins.Attribution.apply
      Provider_plugins.Attribution.nvidia [ custom ]
  in
  check "nvidia billing preserved"
    (List.assoc_opt "X-BILLING-INVOKE-ORIGIN"
       (Option.value (List.hd applied).Models_catalog.headers ~default:[])
    = Some "CustomOrigin")

(* ---------- file-write.test.ts ----------
   Approvals serialize across Locations on the process-global
   per-file lock; interruption (exception) releases it. *)
let () =
  let dir = Filename.temp_file "ut-core20" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let target = Filename.concat dir "shared.txt" in
  let oc = open_out target in
  output_string oc "before";
  close_out oc;
  let order = ref [] in
  let first_entered = ref false in
  let release_first = ref false in
  let first =
    Thread.create
      (fun () ->
        File_mutation.with_path target (fun () ->
            order := "first-approval" :: !order;
            first_entered := true;
            while not !release_first do
              Thread.delay 0.005
            done;
            order := "first-done" :: !order))
      ()
  in
  while not !first_entered do
    Thread.delay 0.005
  done;
  let second_entered = ref false in
  let second =
    Thread.create
      (fun () ->
        File_mutation.with_path target (fun () ->
            second_entered := true;
            order := "second-approval" :: !order;
            let oc = open_out target in
            output_string oc "second";
            close_out oc))
      ()
  in
  Thread.delay 0.1;
  check "second approval blocked" (not !second_entered);
  release_first := true;
  Thread.join first;
  Thread.join second;
  check "approval order"
    (List.rev !order
    = [ "first-approval"; "first-done"; "second-approval" ]);
  let ic = open_in target in
  let content = really_input_string ic (in_channel_length ic) in
  close_in ic;
  check "second write landed" (content = "second");
  (* exception releases the lock *)
  (try
     File_mutation.with_path target (fun () -> failwith "interrupt")
   with Failure _ -> ());
  let reacquired = ref false in
  let third =
    Thread.create
      (fun () ->
        File_mutation.with_path target (fun () -> reacquired := true))
      ()
  in
  Thread.join third;
  check "lock released on exception" !reacquired;
  Sys.remove target;
  Unix.rmdir dir

let () = print_endline "test_ut_core20 ok"
