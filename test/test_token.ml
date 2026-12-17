(* Token overflow false positive: a model whose output limit equals
   its context (Flint 262144/262144) must not send max_tokens=256000
   on a tiny prompt -- the provider counts input + max_new_tokens
   against the context. model-request.ts outputLimit fits the
   output limit to the room the prompt leaves (primary headroom
   1%); the compaction fitOutput cap applies on legacy routes too. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let model =
  {
    (Models_catalog.empty_model "opencode" "flint-1.1-free") with
    limit_context = 262_144;
    limit_output = 262_144;
  }

let request history : Session_runner.request =
  {
    session_id = "ses_test";
    agent = Agent.default_info "build";
    model =
      { Message.id = "flint-1.1-free"; providerID = "opencode"; variant = None };
    step = 1;
    attempt = 1;
    last_step = false;
    system = [ String.make 40_000 's' ];
    history;
  }

let () =
  (* tiny prompt: fitted well below the old flat 256000, and
     estimate + max stays inside the context *)
  let fitted =
    Runner_provider.fitted_output_limit ~kind:"primary" ~tools:[] model
      (request [ Message.user "hi" ])
  in
  check "fitted below flat cap" (fitted < 256_000);
  check "fitted leaves headroom"
    (fitted <= int_of_float (262_144. *. 0.99));
  (* huge tool result history: output shrinks to the floor, never
     negative or the full catalog limit *)
  let big =
    Message.assistant ~agent:"build"
      ~model:
        {
          Message.id = "flint-1.1-free";
          providerID = "opencode";
          variant = None;
        }
      [
        Message.Tool
          {
            id = "call_1";
            name = "webfetch";
            executed = None;
            native = None;
            state =
              Message.Completed
                {
                  input = [];
                  content =
                    [ Message.ToolText { text = String.make 1_200_000 'x' } ];
                  metadata = None;
                };
            time_created = 0L;
            time_ran = None;
            time_completed = None;
          };
      ]
  in
  let fitted_big =
    Runner_provider.fitted_output_limit ~kind:"primary" ~tools:[] model
      (request [ Message.user "hi"; big ])
  in
  check "big history floor" (fitted_big = 1_024);
  (* compaction kind: no headroom, still fitted *)
  let fitted_compaction =
    Runner_provider.fitted_output_limit ~kind:"compaction" ~tools:[] model
      (request [ Message.user "hi" ])
  in
  check "compaction fitted" (fitted_compaction > fitted);
  check "compaction inside context" (fitted_compaction < 262_144);
  (* fitOutput cap applies (legacy route shares the ref) *)
  Runner_provider.output_cap := Some 4_096;
  check "cap lowers" (Runner_provider.apply_output_cap (Some 200_000) = Some 4_096);
  check "cap fills none" (Runner_provider.apply_output_cap None = Some 4_096);
  check "routing shares cap" (Runner_routing.output_cap == Runner_provider.output_cap);
  Runner_provider.output_cap := None;
  check "no cap passthrough"
    (Runner_provider.apply_output_cap (Some 200_000) = Some 200_000);
  print_endline "test_token ok"
