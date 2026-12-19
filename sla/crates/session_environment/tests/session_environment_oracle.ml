(* Differential oracle for the session_environment crate:
   canonical lines from the OCaml original
   (lib/session_environment.ml). *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let vars_canon vars =
  "["
  ^ String.concat ","
      (List.map (fun (k, v) -> "(" ^ esc k ^ "=" ^ esc v ^ ")") vars)
  ^ "]"

let report_get label t id =
  Printf.printf "%s get(%s)=%s\n" label (esc id)
    (match Session_environment.get t id with
     | Some vars -> vars_canon vars
     | None -> "none")

let vars_ab = [ ("A", "1"); ("B", "2") ]

let () =
  let t = Session_environment.create () in
  report_get "E0" t "s1";
  Session_environment.set t "s1" vars_ab;
  report_get "E1" t "s1";
  report_get "E2" t "s2";
  Session_environment.set t "s1" [ ("C", "3") ];
  report_get "E3" t "s1";
  Session_environment.set t "s2" [];
  report_get "E4" t "s2";
  Session_environment.clear t "s1";
  report_get "E5" t "s1";
  report_get "E6" t "s2";
  Session_environment.clear t "missing";
  report_get "E7" t "s2";
  Session_environment.set t "s1" vars_ab;
  report_get "E8" t "s1";
  let t = Session_environment.create () in
  let v = ref vars_ab in
  Session_environment.set t "s" !v;
  v := !v @ [ ("EXTRA", "x") ];
  report_get "E9" t "s";
  let alias = t in
  Session_environment.set alias "s2" vars_ab;
  report_get "E10" t "s2";
  Session_environment.clear t "s2";
  report_get "E11" alias "s2";
  let t = Session_environment.create () in
  Session_environment.set t "" vars_ab;
  report_get "E12" t "";
  report_get "E13" t "x";
  Session_environment.set t "a\000b" vars_ab;
  report_get "E14" t "a\000b";
  report_get "E15" t "a";
  let t = Session_environment.create () in
  for i = 0 to 39 do
    Session_environment.set t
      (Printf.sprintf "sess-%d" i)
      [ ("IDX", string_of_int i) ]
  done;
  report_get "E16" t "sess-0";
  report_get "E17" t "sess-17";
  report_get "E18" t "sess-39";
  report_get "E19" t "sess-40";
  let big =
    List.init 40 (fun j ->
        (Printf.sprintf "K%d" j, Printf.sprintf "V%d" j))
  in
  Session_environment.set t "big" big;
  report_get "E20" t "big";
  Session_environment.set t "big" [ ("ONLY", "1") ];
  report_get "E21" t "big";
  report_get "E22" t "sess-5";
  Session_environment.set Session_environment.global "g1" vars_ab;
  report_get "E23" Session_environment.global "g1";
  Session_environment.clear Session_environment.global "g1";
  report_get "E24" Session_environment.global "g1"
