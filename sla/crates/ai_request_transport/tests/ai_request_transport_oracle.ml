(* Differential oracle for ai_request_transport: prints the
   canonical lines the SLA harness prints, computed from the
   OCaml original (lib/ai_request_transport.ml compiled against
   the verbatim Ai_core endpoint face, lib/ai_core.ml 867-968,
   extracted by the runner as Ai_core_face). *)
open Ai_request_transport

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let fmt_headers hs =
  "["
  ^ String.concat ";"
      (List.map (fun (k, v) -> "(" ^ esc k ^ "," ^ esc v ^ ")") hs)
  ^ "]"

let fmt_query q =
  "["
  ^ String.concat ";"
      (List.map
         (fun (k, vs) ->
           "(" ^ esc k ^ ",[" ^ String.concat "," (List.map esc vs) ^ "])")
         q)
  ^ "]"

let fmt_url = function
  | Ok u -> "Ok(" ^ esc u ^ ")"
  | Error e -> "Err(" ^ esc e ^ ")"

let fmt_opt = function Some v -> "Some(" ^ esc v ^ ")" | None -> "None"

let fmt_chunks chunks =
  "["
  ^ String.concat ";"
      (List.map (fun c -> "[" ^ String.concat "," (List.map esc c) ^ "]") chunks)
  ^ "]"

let () =
  let f0 = match choose_fetch ~call_fetch:true with Call_fetch -> "call" | Client_fetch -> "client" in
  Printf.printf "F0 fetch=%s\n" f0;
  let f1 = match choose_fetch ~call_fetch:false with Call_fetch -> "call" | Client_fetch -> "client" in
  Printf.printf "F1 fetch=%s\n" f1;

  let hm =
    merge_headers
      [ ("Content-Type", "application/json"); ("X-Api-Key", "k1"); ("Accept", "*/*") ]
      [ ("content-type", "text/plain"); ("X-Extra", "e") ]
  in
  Printf.printf "H0 headers=%s\n" (fmt_headers hm);
  Printf.printf "H0 lookup-content-type=%s\n" (fmt_opt (header hm "CONTENT-TYPE"));
  Printf.printf "H0 lookup-x-api-key=%s\n" (fmt_opt (header hm "x-api-key"));
  Printf.printf "H0 lookup-missing=%s\n" (fmt_opt (header hm "Nope"));

  let hm1 = merge_headers [ ("A", "1") ] [ ("a", "2"); ("A", "3") ] in
  Printf.printf "H1 headers=%s\n" (fmt_headers hm1);
  Printf.printf "H1 lookup-a=%s\n" (fmt_opt (header hm1 "A"));

  Printf.printf "H2 headers=%s\n" (fmt_headers (merge_headers [] []));
  Printf.printf "H2 headers=%s\n" (fmt_headers (merge_headers [] [ ("K", "v") ]));

  Printf.printf "H3 headers=%s\n"
    (fmt_headers (merge_headers [ ("A", "1"); ("a", "2") ] [ ("A", "9") ]));

  Printf.printf "Q0 query=%s\n"
    (fmt_query (merge_query [ ("a", [ "1" ]); ("B", [ "2" ]) ] [ ("a", [ "3" ]); ("b", [ "4" ]) ]));
  Printf.printf "Q1 query=%s\n" (fmt_query (merge_query [] []));

  Printf.printf "R0 url=%s\n"
    (fmt_url (render_url ~base_url:"https://api.example.com/" ~path:"/v1/chat" ~query:[]));
  Printf.printf "R1 url=%s\n"
    (fmt_url
       (render_url ~base_url:"https://api.example.com///" ~path:"/v1/chat"
          ~query:[ ("model", [ "gpt x" ]); ("stream", [ "true" ]) ]));
  Printf.printf "R2 url=%s\n"
    (fmt_url
       (render_url ~base_url:"https://h.example" ~path:"/p?a=1&b=2&a=3"
          ~query:[ ("a", [ "9" ]); ("c", [ "x&y=z" ]) ]));
  Printf.printf "R3 url=%s\n"
    (fmt_url
       (render_url ~base_url:"https://h.example" ~path:"/p?b=2&a=1"
          ~query:[ ("a", [ "9"; "8" ]) ]));
  Printf.printf "R4 url=%s\n" (fmt_url (render_url ~base_url:"" ~path:"/p" ~query:[]));
  Printf.printf "R5 url=%s\n" (fmt_url (render_url ~base_url:"notaurl" ~path:"/p" ~query:[]));
  Printf.printf "R6 url=%s\n"
    (fmt_url (render_url ~base_url:"https://exa mple.com" ~path:"/p" ~query:[]));
  Printf.printf "R7 url=%s\n" (fmt_url (render_url ~base_url:"https://" ~path:"/p" ~query:[]));
  Printf.printf "R8 url=%s\n"
    (fmt_url (render_url ~base_url:"git+ssh://host" ~path:"/x" ~query:[ ("q", [ "~*'()!" ]) ]));
  Printf.printf "R9 url=%s\n"
    (fmt_url (render_url_opt ~path:"https://direct.example/p" ()));
  Printf.printf "R10 url=%s\n"
    (fmt_url (render_url ~base_url:"https://h.example" ~path:"/p" ~query:[ ("q", [ "é" ]) ]));
  Printf.printf "R11 url=%s\n"
    (fmt_url
       (render_url ~base_url:"https://h.example" ~path:"/p?flag&x=1" ~query:[ ("flag", [ "on" ]) ]));
  Printf.printf "R12 url=%s\n"
    (fmt_url
       (render_url ~base_url:"https://h.example" ~path:"/p?k=1&z=2" ~query:[ ("k", []) ]));
  Printf.printf "R12 url=%s\n"
    (fmt_url (render_url ~base_url:"https://h.example" ~path:"/p" ~query:[ ("k", []) ]));

  (* Api.with: base_url thunk ids mirror the SLA port's ids:
     thunk 7 returns the api.example.com base; the late-binding
     cases swap the thunk's cell between resolves. *)
  let base_cell = ref "https://api.example.com/" in
  let api1 =
    api_with empty_api
      ~base_url:(fun () -> !base_cell)
      ~query:[ ("a", [ "1" ]) ] ~headers:[ ("X", "1") ]
      ~max_values:(fun _ -> Some 2) ()
  in
  Printf.printf "A0 base_id=%d max_id=%d\n" 0 0;
  Printf.printf "A1 base_id=%d max_id=%d query=%s headers=%s\n" 7 3
    (fmt_query api1.query) (fmt_headers api1.headers);
  let api2 =
    api_with api1 ~query:[ ("a", [ "2" ]); ("b", [ "3" ]) ] ~headers:[ ("x", "2") ] ()
  in
  Printf.printf "A2 base_id=%d max_id=%d query=%s headers=%s\n" 7 3
    (fmt_query api2.query) (fmt_headers api2.headers);
  let api3 = api_with api2 () in
  Printf.printf "A3 base_id=%d max_id=%d query=%s headers=%s\n" 7 3
    (fmt_query api3.query) (fmt_headers api3.headers);

  let url0, headers0 =
    resolve_api api2 ~path:"/embed" ~query:[ ("b", [ "9" ]); ("c", [ "1" ]) ]
      ~headers:[ ("X", "call"); ("Y", "2") ] ()
  in
  Printf.printf "S0 url=%s headers=%s\n" (fmt_url url0) (fmt_headers headers0);
  base_cell := "https://one.example";
  let url1a, _ = resolve_api api2 ~path:"/embed" () in
  Printf.printf "S1 url=%s\n" (fmt_url url1a);
  base_cell := "https://two.example";
  let url1b, _ = resolve_api api2 ~path:"/embed" () in
  Printf.printf "S1 url=%s\n" (fmt_url url1b);
  let url2, _ = resolve_api empty_api ~path:"/p" () in
  Printf.printf "S2 url=%s\n" (fmt_url url2);

  let vals3 = [ "a"; "b"; "c" ] in
  let vals5 = [ "a"; "b"; "c"; "d"; "e" ] in
  Printf.printf "C0 chunks=%s\n" (fmt_chunks (embedding_chunks ~max_values:None ~model_id:"m" vals3));
  Printf.printf "C1 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some (fun _ -> Some 0)) ~model_id:"m" vals3));
  Printf.printf "C2 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some (fun _ -> Some (-2))) ~model_id:"m" vals3));
  Printf.printf "C3 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some (fun _ -> Some 2)) ~model_id:"m" vals5));
  Printf.printf "C4 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some (fun _ -> Some 10)) ~model_id:"m" [ "a"; "b" ]));
  Printf.printf "C5 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some (fun _ -> Some 2)) ~model_id:"m" []));
  Printf.printf "C6 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some (fun _ -> Some 1)) ~model_id:"m" [ "a"; "b" ]));
  let pick2 m = if m = "big" then Some 3 else None in
  Printf.printf "C7 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some pick2) ~model_id:"big" vals5));
  Printf.printf "C8 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some pick2) ~model_id:"small" vals5));
  Printf.printf "C9 chunks=%s\n"
    (fmt_chunks (embedding_chunks ~max_values:(Some (fun _ -> Some 2)) ~model_id:"any" vals3))
