open Ocaml_opencode_lib

let assistant ~input ~output ~cost =
  Message.assistant_text ~agent:"build"
    ~model:{ id = "m"; providerID = "opencode"; variant = None }
    ~cost
    ~tokens:
      {
        Message.input;
        output;
        reasoning = 0.;
        cache_read = 0.;
        cache_write = 0.;
      }
    "hi"

let () =
  let session = Session.create_new ~title:"Ctx" () in
  let data =
    {
      Tui_wiring.empty_data with
      context_limits = [ ("opencode/m", 1000) ];
    }
  in
  let state =
    Tui_wiring.create_state ~width:160 ~height:40 ~model:"m"
      ~provider:"opencode" ~directory:(Sys.getcwd ()) ~data session
  in
  assert (state.sidebar.tokens = None);
  (* step 1 finishes mid-turn: sidebar picks usage up live *)
  ignore
    (Session.add_message session
       (assistant ~input:100. ~output:50. ~cost:0.5));
  let state = Tui_wiring.refresh_sidebar_usage state data in
  assert (state.sidebar.tokens = Some 150);
  assert (state.sidebar.percent = Some 15);
  assert (state.sidebar.cost = 0.5);
  (* unchanged usage returns physically same state (draw skip) *)
  let again = Tui_wiring.refresh_sidebar_usage state data in
  assert (again == state);
  (* step 2 (tool turn) grows usage before turn settles *)
  ignore
    (Session.add_message session
       (assistant ~input:400. ~output:100. ~cost:0.25));
  let state = Tui_wiring.refresh_sidebar_usage state data in
  assert (state.sidebar.tokens = Some 500);
  assert (state.sidebar.percent = Some 50);
  assert (state.sidebar.cost = 0.75);
  print_endline "test_ctxlive ok"
