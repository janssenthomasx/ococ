(* provider15: WS pool rotate/metrics/close/hooks + explicit
   transport on other Responses routes (websocket-pool.ts). *)
open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let () =
  (* local bun WS server: echoes response.created/completed *)
  let server_script =
    "const srv=Bun.serve({port:0,fetch(req,s){if(s.upgrade(req))return;"
    ^ "return new Response('no',{status:400})},websocket:{message(ws,m){"
    ^ "const id='resp_'+Math.random().toString(36).slice(2,8);"
    ^ "ws.send(JSON.stringify({type:'response.created',response:{id}}));"
    ^ "ws.send(JSON.stringify({type:'response.completed',response:{id,"
    ^ "output:[{type:'message',role:'assistant',content:[{type:'output_text',text:'hi'}]}]}}))}}});"
    ^ "console.log(srv.port);process.stdin.on('end',()=>process.exit(0))"
  in
  let ic, oc, _ec =
    Unix.open_process_args_full "bun" [| "bun"; "-e"; server_script |]
      (Unix.environment ())
  in
  let port = int_of_string (String.trim (input_line ic)) in
  let url = Printf.sprintf "http://127.0.0.1:%d/responses" port in
  let body =
    {|{"model":"m","input":[{"role":"user","content":"hi"}],"stream":true}|}
  in
  let request () =
    Provider_transport.make_request ~url ~body ()
  in
  let events = ref [] in
  Responses_ws.on_event :=
    (fun event -> events := event.Responses_ws.type_ :: !events);
  Responses_ws.reset_metrics ();
  let frames = ref 0 in
  let run ?rotate_after_ms ?on_send ?on_receive session =
    Responses_ws.execute ~session ~name:"OpenAI Responses"
      ~idle_timeout_ms:5000 ?rotate_after_ms ?on_send ?on_receive
      (request ()) ~on_payload:(fun _ -> incr frames)
  in
  check "first done" (run "s1" = Responses_ws.Done);
  check "reuse done" (run "s1" = Responses_ws.Done);
  check "connect once"
    (List.assoc_opt "connect" (Responses_ws.metrics ()) = Some 1);
  check "reuse once"
    (List.assoc_opt "reuse" (Responses_ws.metrics ()) = Some 1);
  check "terminal twice"
    (List.assoc_opt "terminal" (Responses_ws.metrics ()) = Some 2);
  (* age rotation: rotate_after 0 forces a fresh socket *)
  check "rotate done" (run ~rotate_after_ms:0 "s1" = Responses_ws.Done);
  check "rotation counted"
    (List.assoc_opt "rotation" (Responses_ws.metrics ()) = Some 1);
  check "connect twice"
    (List.assoc_opt "connect" (Responses_ws.metrics ()) = Some 2);
  (* interceptor hooks *)
  let sent = ref "" and received = ref 0 in
  check "hooks done"
    (run "s2"
       ~on_send:(fun frame ->
         sent := frame;
         frame)
       ~on_receive:(fun frame ->
         incr received;
         frame)
     = Responses_ws.Done);
  check "on_send saw create"
    (String.length !sent > 0
    && Responses_ws.string_field "type"
         (match Json.parse !sent with Ok json -> json | Error _ -> Json.Null)
       = Some "response.create");
  check "on_receive frames" (!received >= 2);
  (* close forgets session incl. fallback; next run reconnects *)
  Responses_ws.close "s1";
  check "close counted"
    (Option.value (List.assoc_opt "close" (Responses_ws.metrics ()))
       ~default:0
     >= 1);
  let connects_before =
    Option.value (List.assoc_opt "connect" (Responses_ws.metrics ()))
      ~default:0
  in
  check "after close done" (run "s1" = Responses_ws.Done);
  check "reconnected"
    (Option.value (List.assoc_opt "connect" (Responses_ws.metrics ()))
       ~default:0
     = connects_before + 1);
  Responses_ws.close_all ();
  check "events emitted" (List.mem "send" !events);
  (* connect failure: sticky fallback + metrics *)
  let dead =
    Provider_transport.make_request
      ~url:"http://127.0.0.1:1/responses" ~body ()
  in
  check "dead fallback"
    (Responses_ws.execute ~session:"dead" ~name:"OpenAI Responses"
       ~idle_timeout_ms:5000 ~connect_timeout_ms:3000 dead
       ~on_payload:(fun _ -> ())
     = Responses_ws.Fallback);
  check "connect-failure counted"
    (Option.value
       (List.assoc_opt "connect-failure" (Responses_ws.metrics ()))
       ~default:0
     >= 1);
  check "sticky fallback"
    (Responses_ws.execute ~session:"dead" ~name:"OpenAI Responses"
       ~idle_timeout_ms:5000 dead ~on_payload:(fun _ -> ())
     = Responses_ws.Fallback);
  Responses_ws.close "dead";
  close_out oc;
  print_endline "test_provider15 ok"
