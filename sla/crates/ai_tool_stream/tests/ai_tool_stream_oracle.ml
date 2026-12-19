(* Differential oracle for ai_tool_stream: prints the canonical
   lines ai_tool_stream_harness.sla prints, computed from the
   OCaml original (lib/ai_tool_stream.ml compiled against
   lib/json.ml and the verbatim Ai_core partial-JSON face,
   lib/ai_core.ml 164-483, extracted by the runner as
   Ai_core_face). *)
open Ai_tool_stream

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

let fmt_state state =
  "["
  ^ String.concat ";"
      (List.map
         (fun (key, (e : entry)) ->
           "(" ^ esc key ^ "," ^ esc e.id ^ "," ^ esc e.name ^ "," ^ esc e.text
           ^ "," ^ (if e.provider_executed then "true" else "false") ^ ")")
         state)
  ^ "]"

let fmt_events events =
  "["
  ^ String.concat ";"
      (List.map (fun e -> esc (Json.to_string (event_to_json e))) events)
  ^ "]"

let print_step tag = function
  | Ok (state, events) ->
      Printf.printf "%s ok events=%s state=%s\n" tag (fmt_events events)
        (fmt_state state)
  | Error message -> Printf.printf "%s Err(%s)\n" tag (esc message)

let print_state tag state =
  Printf.printf "%s state=%s\n" tag (fmt_state state)

let case_partial tag text =
  Printf.printf "%s input=%s\n" tag (esc (Json.to_string (partial_input text)))

let () =
  (* A *)
  let st = ref empty in
  (match
     append_or_start ~adapter:() !st "k1"
       { d_id = Some "t1"; d_name = Some "search"; d_text = "{\"q\":" }
       ~missing:"missing tool"
   with
   | Ok (s, ev) as r -> st := s; print_step "A1" r
   | Error _ as r -> print_step "A1" r);
  (match
     append_or_start ~adapter:() !st "k1"
       { d_id = None; d_name = None; d_text = "\"x\"" }
       ~missing:"missing tool"
   with
   | Ok (s, ev) as r -> st := s; print_step "A2" r
   | Error _ as r -> print_step "A2" r);
  (match append_existing ~adapter:() !st "k1" "}" ~missing:"missing tool" with
   | Ok (s, ev) as r -> st := s; print_step "A3" r
   | Error _ as r -> print_step "A3" r);
  print_step "A4" (finish ~adapter:() !st "k1" ());

  (* B *)
  print_step "B1"
    (append_or_start ~adapter:() empty "k2"
       { d_id = None; d_name = Some "n"; d_text = "x" } ~missing:"no tool k2");
  print_step "B2"
    (append_or_start ~adapter:() empty "k2"
       { d_id = Some ""; d_name = Some "n"; d_text = "x" } ~missing:"no tool k2");
  print_step "B3"
    (append_existing ~adapter:() empty "nope" "x" ~missing:"no tool nope");

  (* C *)
  let st = start empty "k3" ~id:"t3" ~name:"calc" ~input:"{\"a\":1" () in
  print_state "C0" st;
  (match append_existing ~adapter:() st "k3" "2}" ~missing:"missing" with
   | Ok (s, ev) as r ->
       print_step "C1" r;
       print_step "C2" (finish ~adapter:() s "k3" ())
   | Error _ as r -> print_step "C1" r);

  (* D/E *)
  let st = start empty "k4" ~id:"t4" ~name:"bad" ~input:"{bad" () in
  print_step "D1" (finish ~adapter:() st "k4" ());
  let st = start empty "k5" ~id:"t5" ~name:"prov" ~input:"{bad" ~provider_executed:true () in
  print_step "E1" (finish ~adapter:() st "k5" ());

  (* F/G/H *)
  let st = start empty "k6" ~id:"t6" ~name:"fin" ~input:"{\"x\":1}" () in
  print_step "F1" (finish ~adapter:() st "k6" ~final:"{\"y\":2}" ());
  let st = start empty "k7" ~id:"t7" ~name:"fin2" ~input:"{\"x\":1}" () in
  print_step "G1" (finish ~adapter:() st "k7" ~final:"oops" ());
  print_step "H1" (finish ~adapter:() empty "zz" ());

  (* I/J *)
  let st = start empty "k8" ~id:"t8" ~name:"a" ~input:"{\"n\":1}" () in
  let st = start st "k9" ~id:"t9" ~name:"b" ~input:"{bad" () in
  let st = start st "k10" ~id:"t10" ~name:"c" ~input:"[1,2]" () in
  print_step "I1" (finish_all ~adapter:() st);
  let st = start empty "k11" ~id:"t11" ~name:"pb" ~input:"{bad" ~provider_executed:true () in
  let st = start st "k12" ~id:"t12" ~name:"ok" ~input:"{}" () in
  print_step "J1" (finish_all ~adapter:() st);

  (* K/L/M *)
  let st = start empty "k13" ~id:"orig" ~name:"orig_name" ~input:"" () in
  print_step "K1"
    (append_or_start ~adapter:() st "k13"
       { d_id = Some "other"; d_name = Some "other_name"; d_text = "{}" }
       ~missing:"missing");
  let st = start empty "k14" ~id:"t14" ~name:"empty" ~input:"" () in
  print_step "L1" (finish ~adapter:() st "k14" ());
  let st = start empty "k14" ~id:"t14" ~name:"empty" ~input:"  " () in
  print_step "M1" (finish ~adapter:() st "k14" ());

  (* N *)
  (match
     append_or_start ~adapter:() empty "k15"
       { d_id = Some "t15"; d_name = Some "multi"; d_text = "{\"a\":1,\"b\":" }
       ~missing:"missing"
   with
   | Ok (s, ev) as r -> (
       print_step "N1" r;
       match append_existing ~adapter:() s "k15" "\"z\"}" ~missing:"missing" with
       | Ok (s2, ev2) as r2 ->
           print_step "N2" r2;
           print_step "N3" (finish ~adapter:() s2 "k15" ())
       | Error _ as r2 -> print_step "N2" r2)
   | Error _ as r -> print_step "N1" r);

  (* O *)
  let st = start empty "k16" ~id:"t16" ~name:"first" ~input:"1" () in
  let st = start st "k17" ~id:"t17" ~name:"second" ~input:"2" () in
  let st = start st "k16" ~id:"t16b" ~name:"first_b" ~input:"3" ~provider_executed:true () in
  print_state "O1" st;

  (* T *)
  case_partial "T0" "";
  case_partial "T1" "   ";
  case_partial "T2" "{\"a\":";
  case_partial "T3" "{\"a\":1,";
  case_partial "T4" "[1,2";
  case_partial "T5" "\"abc";
  case_partial "T6" "tru";
  case_partial "T7" "nul";
  case_partial "T8" "-";
  case_partial "T9" "12e";
  case_partial "T10" "{\"a\":\"b\\";
  case_partial "T11" "{\"a\":1}extra";
  case_partial "T12" "  [1,2]  ";
  case_partial "T13" "{\"a\":1,\"a\":2}";
  case_partial "T14" "{\"a\":1,\"a\":2";
  case_partial "T15" "[1,2,]";
  case_partial "T16" "Infinity";
  case_partial "T17" "NaN";
  case_partial "T18" "-Infinity";
  case_partial "T19" "{\"a\": tru}";
  case_partial "T20" "{\"a\":1,\"b\":2,\"a\":3";
  case_partial "T21" "[1,{\"x\":2";
  case_partial "T22" "\"a\\u004";
  case_partial "T23" "{\"k\": [1, 2";
  case_partial "T24" "12.5e3";
  case_partial "T25" "{\"a\":-}";
  case_partial "T26" "fals";
  case_partial "T27" "{\"a\":\"x";
  case_partial "T28" "[\"a\",\"b";
  case_partial "T29" "{\"a\":1} ";
  case_partial "T30" "  {\"a\" : 1 }  "
