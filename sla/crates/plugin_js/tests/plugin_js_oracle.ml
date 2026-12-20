(* Differential oracle for the plugin_js crate: runs the
   real lib/plugin_js.ml (+ real lib/json.ml, mirror stubs
   for Plugin / Ai_freeform) against scripted fake plugin
   processes (fake_plugin.ml) over real fork/pipe NDJSON.
   Mirrors plugin_js_harness.sla line for line: same
   scenarios, same canonical prints. The SLA side scripts
   the same transport outcomes as injected facts. *)

open Plugin_js

let fake_path = Sys.argv.(1)

(* ---- canonical printing (mirrored in the harness) ---- *)

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if n >= 32 && n < 127 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents buf

let hash s =
  let h = ref 5381 in
  String.iter (fun c -> h := ((!h * 33) + Char.code c) mod 1000000007) s;
  !h

let canon s =
  let len = String.length s in
  if len <= 120 then esc s
  else
    Printf.sprintf "len=%d h=%d head=%s tail=%s" len (hash s)
      (esc (String.sub s 0 40))
      (esc (String.sub s (len - 40) 40))

let jprint j = canon (Json.to_string j)

let bool_str b = if b then "true" else "false"
let opt_esc = function None -> "-" | Some s -> esc s
let opt_jprint = function None -> "-" | Some j -> jprint j

let st label (host : host) =
  Printf.printf "ST %s next=%d closed=%d buf=%s tail=%s ev=%d stash=[%s]\n"
    label host.next_id
    (if host.closed then 1 else 0)
    (canon host.buffer) (canon host.stderr_tail)
    (List.length host.events)
    (String.concat "," (List.map (fun (i, _) -> string_of_int i) host.stashed));
  flush stdout

let rj label = function
  | Ok v -> Printf.printf "RJ %s ok %s\n" label (jprint v)
  | Error e -> Printf.printf "RJ %s err %s\n" label (canon e)

let ru label = function
  | Ok () -> Printf.printf "RU %s ok\n" label
  | Error e -> Printf.printf "RU %s err %s\n" label (canon e)

let rr label = function
  | Ok v -> Printf.printf "RR %s ok %s\n" label (jprint v)
  | Error f ->
      Printf.printf "RR %s fail type=%s msg=%s data=%s\n" label (esc f.type_)
        (canon f.message) (opt_jprint f.data)

let ld label (l : loaded) =
  Printf.printf "LD %s id=%s\n" label (esc l.id);
  Printf.printf "LD %s hooks=[%s]\n" label
    (String.concat ";"
       (List.map
          (fun (h : hook_registration) ->
            esc h.domain ^ "/" ^ esc h.name ^ "/" ^ opt_esc h.provider_id)
          l.hooks));
  Printf.printf "LD %s tools=[%s]\n" label
    (String.concat ";"
       (List.map
          (fun (t : tool_info) ->
            let ff =
              match t.freeform with
              | None -> "-"
              | Some f ->
                  let text =
                    match f with
                    | Ai_freeform.Text _ -> ""
                    | Ai_freeform.Lark { grammar; _ } -> grammar
                    | Ai_freeform.Regex { pattern; _ } -> pattern
                  in
                  Ai_freeform.format_type f ^ ":" ^ esc text ^ ":"
                  ^ opt_esc (Ai_freeform.format_field f)
            in
            esc t.name ^ "|" ^ esc t.description ^ "|" ^ opt_jprint t.input
            ^ "|"
            ^ (match t.async_ with
               | None -> "-"
               | Some b -> bool_str b)
            ^ "|" ^ opt_jprint t.native ^ "|" ^ ff)
          l.tools));
  Printf.printf "LD %s rpcs=[%s] commands=[%s] transforms=%s\n" label
    (String.concat "," (List.map esc l.rpcs))
    (String.concat ";"
       (List.map
          (fun (c : command_info) -> esc c.name ^ "|" ^ opt_esc c.description)
          l.commands))
    (jprint l.transforms);
  Printf.printf "LD %s art=[%s] artdef=%s\n" label
    (String.concat ";"
       (List.map
          (fun (p : artifact_provider_info) ->
            esc p.artifact_id ^ "|" ^ esc p.artifact_name ^ "|"
            ^ String.concat "," (List.map esc p.capabilities)
            ^ "|"
            ^ String.concat "," (List.map esc p.audiences)
            ^ "|" ^ esc p.default_audience ^ "|" ^ esc p.prompt ^ "|"
            ^ bool_str p.has_read)
          l.artifact_providers))
    (opt_esc l.artifact_default);
  let cbs providers =
    String.concat ";"
      (List.map
         (fun (p : callback_provider_info) ->
           esc p.provider_id ^ "|" ^ opt_esc p.provider_name ^ "|"
           ^ bool_str p.has_init ^ "|" ^ bool_str p.has_base)
         providers)
  in
  Printf.printf "LD %s vcs=[%s] vcsdef=%s wt=[%s] wtdef=%s\n" label
    (cbs l.vcs_providers) (opt_esc l.vcs_default) (cbs l.worktree_providers)
    (opt_esc l.worktree_default)

let ev label host =
  let events = drain_events host in
  List.iteri
    (fun i e -> Printf.printf "EV %s %d %s\n" label i (jprint e))
    events;
  Printf.printf "EV %s count=%d\n" label (List.length events)

(* ---- handler table (mirrored in the harness) ---- *)

type haction =
  | HOk of Json.t
  | HErr of string
  | HEcho
  | HNested of string * Json.t * int * Json.t * string

let make_handler host_ref entries method_name params =
  match List.assoc_opt method_name entries with
  | None -> Error ("unhandled reverse: " ^ method_name)
  | Some (HOk v) -> Ok v
  | Some (HErr e) -> Error e
  | Some HEcho -> Ok params
  | Some (HNested (m, p, mode, fixed_v, fixed_e)) -> (
      match !host_ref with
      | None -> Error "no host"
      | Some h -> (
          match request h m p with
          | Error e -> Error e
          | Ok v ->
              if mode = 1 then Ok fixed_v
              else if mode = 2 then Error fixed_e
              else Ok v))

let std_handler_entries =
  [
    ("storage.get", HOk (Json.Object [ ("v", Json.Number "42") ]));
    ("echo", HEcho);
    ("agent.list", HErr "no agents");
    ("boom", HErr "");
  ]

let nested_handler_entries =
  [
    ("storage.get", HOk (Json.Object [ ("v", Json.Number "42") ]));
    ("echo", HEcho);
    ("agent.list", HErr "no agents");
    ( "outer",
      HNested ("inner", Json.Object [ ("n", Json.Number "1") ], 0, Json.Null, "")
    );
    ( "outer2",
      HNested
        ("inner", Json.Object [ ("n", Json.Number "2") ], 1, Json.String "fixed", "")
    );
    ( "outer3",
      HNested
        ("inner", Json.Object [ ("n", Json.Number "3") ], 2, Json.Null, "fixed-err")
    );
  ]

(* ---- spawn / shutdown / outbound ---- *)

let write_file path text =
  let ch = open_out path in
  output_string ch text;
  close_out ch

let remove_if_exists path = if Sys.file_exists path then Sys.remove path

let print_w label recvlog =
  if Sys.file_exists recvlog then begin
    let ch = open_in recvlog in
    let rec loop i =
      match input_line ch with
      | line ->
          Printf.printf "W %s %d %s\n" label i (canon line);
          loop (i + 1)
      | exception End_of_file -> i
    in
    let count = loop 0 in
    close_in ch;
    Printf.printf "W %s count=%d\n" label count
  end
  else Printf.printf "W %s count=0\n" label

(* The original writes each request frame from a fresh
   writer thread, so a request that returns without the
   plugin having read its frame (stash hit, buffered
   line, instant timeout) races the next request's
   writer for pipe order. The SLA port writes frames
   synchronously in request order. Settle briefly after
   such returns so the observed frame order is the
   deterministic request order on both sides. *)
let settle () = Unix.sleepf 0.05

let do_shutdown label host recvlog =
  let already = host.closed in
  let t0 = Unix.gettimeofday () in
  shutdown host;
  let elapsed = Unix.gettimeofday () -. t0 in
  let bucket =
    if already then "noop" else if elapsed >= 2.5 then "killed" else "fast"
  in
  let eofm =
    if Sys.file_exists (recvlog ^ ".eof") then 1 else 0
  in
  Printf.printf "SD %s %s eofm=%d\n" label bucket eofm;
  flush stdout;
  st label host;
  print_w label recvlog

let spawn_scen label scenario entries_opt =
  let scen = "scen_" ^ label ^ ".txt" in
  let recvlog = "recv_" ^ label ^ ".log" in
  write_file scen scenario;
  remove_if_exists recvlog;
  remove_if_exists (recvlog ^ ".eof");
  remove_if_exists (recvlog ^ ".args");
  let host_ref = ref None in
  let handler =
    Option.map (make_handler host_ref) entries_opt
  in
  match spawn_program ?on_reverse:handler ~program:fake_path ~args:[ scen; recvlog ] () with
  | Error e ->
      Printf.printf "SP %s err %s\n" label (canon e);
      exit 1
  | Ok host ->
      host_ref := Some host;
      Printf.printf "SP %s ok pid>0 args=%s\n" label
        (String.concat ","
           (List.map Filename.basename [ fake_path; scen; recvlog ]));
      (host, recvlog)

let jobj fields = Json.Object fields
let jstr s = Json.String s
let jnum raw = Json.Number raw
let jarr items = Json.Array items

(* ---- scenarios ---- *)

let s01 () =
  let host, recvlog =
    spawn_scen "S01"
      {|R
>{"id":1,"result":{}}
R
>{"id":2,"result":{"echo":[true,null]}}
R
>{"id":3}
R
>{"id":4,"error":"boom"}
R
>{"id":5,"error":42,"result":"r"}
R
>{"id":6,"error":""}
R
|}
      None
  in
  ru "S01.1" (ping host);
  st "S01.1" host;
  rj "S01.2"
    (request host "custom"
       (jobj [ ("a", jarr [ jnum "1"; jnum "2.5"; jstr "x" ]); ("b", Json.Null) ]));
  rj "S01.3" (request host "noresult" (jobj []));
  rj "S01.4" (request host "errstr" (jobj []));
  rj "S01.5" (request host "errnum" (jobj []));
  rj "S01.6" (request host "errempty" (jobj []));
  st "S01.6" host;
  do_shutdown "S01" host recvlog

let s02 () =
  let host, recvlog =
    spawn_scen "S02"
      {|R
>not json
>
>{}
>[1,2]
>42
>"str"
>null
>{"id":null,"result":"x"}
>{"id":true,"result":"x"}
>{"id":"1","result":"x"}
>{"id":1.5,"result":"x"}
>{"id":-5,"result":"neg"}
>{"id":1e2,"result":"hundred"}
>{"id":9007199254740993,"result":"big"}
>{"id":9007199254740991,"result":"maxsafe"}
>{"id":4503599627370496.5,"result":"half"}
>{"id":4503599627370497.5,"result":"half2"}
>{"id":9007199254740991.5,"result":"edge"}
>{"id":0.5,"result":"frac"}
>{"id":1e-999,"result":"tiny"}
>{"id":5e-324,"result":"sub"}
>{"id":-4503599627370496.5,"result":"neghalf"}
>{"id":1.0,"result":"one"}
R
>{"id":2,"result":"two"}
R
|}
      None
  in
  rj "S02.1" (request host "m" (jobj []));
  st "S02.1" host;
  rj "S02.2" (request host "m2" (jobj []));
  st "S02.2" host;
  do_shutdown "S02" host recvlog

let s03 () =
  let host, recvlog =
    spawn_scen "S03"
      {|R
>{"id":3,"result":"three-a"}
>{"id":3,"result":"three-b"}
>{"id":2,"result":"two"}
>{"id":1,"result":"one"}
R
R
R
>{"id":4,"result":"four"}
R
|}
      None
  in
  rj "S03.1" (request host "m" (jobj []));
  st "S03.1" host;
  rj "S03.2" (request host "m" (jobj []));
  st "S03.2" host;
  settle ();
  rj "S03.3" (request host "m" (jobj []));
  st "S03.3" host;
  settle ();
  rj "S03.4" (request host "m" (jobj []));
  st "S03.4" host;
  do_shutdown "S03" host recvlog

let s04 () =
  let host, recvlog =
    spawn_scen "S04"
      {|R
>{"event":"started"}
>{"event":null}
>{"event":{"x":1},"id":1,"result":"no"}
>{"reverse_id":"r9","event":"rev-ev"}
>{"id":1,"result":"done"}
R
>{"id":2,"result":2}
R
|}
      None
  in
  rj "S04.1" (request host "m" (jobj []));
  st "S04.1" host;
  ev "S04.1" host;
  ev "S04.2" host;
  rj "S04.3" (request host "m" (jobj []));
  do_shutdown "S04" host recvlog

let s05 () =
  let host, recvlog =
    spawn_scen "S05"
      {|R
>{"reverse_id":"r1","method":"storage.get","params":{"k":"a"}}
R
>{"id":1,"result":"ok1"}
R
>{"reverseId":7,"method":"echo","params":[1,2]}
R
>{"id":2,"result":"ok2"}
R
>{"reverse_id":null,"method":"echo"}
R
>{"id":3,"result":"ok3"}
R
>{"reverse_id":{"x":1},"method":"agent.list","params":{}}
R
>{"id":4,"result":"ok4"}
R
>{"reverse_id":"r5","method":"unknown.m","params":{}}
R
>{"id":5,"result":"ok5"}
R
>{"reverse_id":"r6"}
>{"method":"echo","params":{}}
>{"reverse_id":"r6","method":42}
>{"id":6,"result":"ok6"}
R
>{"reverseId":"camel","reverse_id":"snake","method":"echo","params":1}
R
>{"id":7,"result":"ok7"}
R
>{"reverse_id":"r8","method":"echo","params":"p","event":"e"}
R
>{"id":8,"result":"ok8"}
R
>{"reverse_id":"r9","method":"boom","params":{}}
R
>{"id":9,"result":"ok9"}
R
|}
      (Some std_handler_entries)
  in
  rj "S05.1" (request host "m" (jobj []));
  rj "S05.2" (request host "m" (jobj []));
  rj "S05.3" (request host "m" (jobj []));
  rj "S05.4" (request host "m" (jobj []));
  rj "S05.5" (request host "m" (jobj []));
  rj "S05.6" (request host "m" (jobj []));
  rj "S05.7" (request host "m" (jobj []));
  rj "S05.8" (request host "m" (jobj []));
  ev "S05.8" host;
  rj "S05.9" (request host "m" (jobj []));
  st "S05.9" host;
  do_shutdown "S05" host recvlog

let s06 () =
  let host, recvlog =
    spawn_scen "S06"
      {|R
>{"reverseId":"c1","method":"storage.get","params":{}}
R
>{"id":1,"result":"x"}
R
>{"reverse_id":9,"method":""}
R
>{"id":2,"result":"y"}
R
|}
      None
  in
  rj "S06.1" (request host "m" (jobj []));
  rj "S06.2" (request host "m" (jobj []));
  do_shutdown "S06" host recvlog

let s06b () =
  let host, recvlog =
    spawn_scen "S06b"
      {|R
>{"reverse_id":"gone","method":"echo","params":1}
X 0
|}
      (Some std_handler_entries)
  in
  rj "S06b.1" (request host "m" (jobj []));
  st "S06b.1" host;
  do_shutdown "S06b" host recvlog

let s07 () =
  let host, recvlog =
    spawn_scen "S07"
      {|R
>{"reverse_id":"a","method":"outer","params":{}}
R
>{"id":2,"result":"in1"}
R
>{"id":1,"result":"out1"}
R
>{"reverse_id":"b","method":"outer","params":{}}
R
>{"id":3,"result":"out2"}
>{"id":4,"result":"in2"}
R
R
>{"reverse_id":"c","method":"outer2","params":{}}
R
>{"id":6,"result":"ignored"}
R
>{"id":5,"result":"out3"}
R
>{"reverse_id":"d","method":"outer3","params":{}}
R
>{"id":8,"result":"z"}
R
>{"id":7,"result":"out4"}
R
>{"reverse_id":"e","method":"outer","params":{}}
R
>{"id":10,"error":"inner boom"}
R
>{"id":9,"result":"out5"}
R
|}
      (Some nested_handler_entries)
  in
  rj "S07.1" (request host "m" (jobj []));
  st "S07.1" host;
  rj "S07.2" (request host "m" (jobj []));
  st "S07.2" host;
  rj "S07.3" (request host "m" (jobj []));
  rj "S07.4" (request host "m" (jobj []));
  rj "S07.5" (request host "m" (jobj []));
  st "S07.5" host;
  do_shutdown "S07" host recvlog

let s08 () =
  let host, recvlog =
    spawn_scen "S08"
      {|R
S 700
>{"id":1,"result":"late"}
R
>{"id":2,"result":"two"}
R
S 700
>{"id":3,"result":"three-late"}
R
|}
      None
  in
  rj "S08.1" (request ~timeout_ms:200 host "m" (jobj []));
  st "S08.1" host;
  rj "S08.2" (request ~timeout_ms:5000 host "m" (jobj []));
  st "S08.2" host;
  rj "S08.3" (request ~timeout_ms:200 host "m" (jobj []));
  st "S08.3" host;
  do_shutdown "S08" host recvlog

let s09 () =
  let host, recvlog =
    spawn_scen "S09"
      {|R
>>{"id":1,"result":"one"}\n{"id":2,"result":"two"}\n
R
R
S 300
>{"id":3,"result":"three"}
R
>{"id":4,"result":"four"}
R
|}
      None
  in
  rj "S09.1" (request ~timeout_ms:5000 host "m" (jobj []));
  st "S09.1" host;
  rj "S09.2" (request ~timeout_ms:0 host "m" (jobj []));
  st "S09.2" host;
  settle ();
  rj "S09.3" (request ~timeout_ms:0 host "m" (jobj []));
  st "S09.3" host;
  settle ();
  rj "S09.4" (request ~timeout_ms:5000 host "m" (jobj []));
  st "S09.4" host;
  do_shutdown "S09" host recvlog

let s10a () =
  let host, recvlog =
    spawn_scen "S10a"
      {|R
E boom line
X 3
|}
      None
  in
  rj "S10a.1" (request host "m" (jobj []));
  st "S10a.1" host;
  do_shutdown "S10a" host recvlog

let s10b () =
  let host, recvlog =
    spawn_scen "S10b"
      {|R
E< \x0b\x0c  hi \x0c\x0b
X 0
|}
      None
  in
  rj "S10b.1" (request host "m" (jobj []));
  st "S10b.1" host;
  do_shutdown "S10b" host recvlog

let s10c () =
  let host, recvlog =
    spawn_scen "S10c"
      {|R
E<  \t\r\n\x0c  hi there  \x0c\r\n\t 
X 0
|}
      None
  in
  rj "S10c.1" (request host "m" (jobj []));
  st "S10c.1" host;
  do_shutdown "S10c" host recvlog

let s10d () =
  let host, recvlog =
    spawn_scen "S10d"
      {|R
>>{"id":1,"res
X 0
|}
      None
  in
  rj "S10d.1" (request host "m" (jobj []));
  st "S10d.1" host;
  do_shutdown "S10d" host recvlog

let s10e () =
  let host, recvlog = spawn_scen "S10e" {|X 0
|} None in
  rj "S10e.1" (request host "m" (jobj []));
  st "S10e.1" host;
  do_shutdown "S10e" host recvlog

let s10f () =
  let host, recvlog =
    spawn_scen "S10f"
      {|R
E first
E second
X 1
|}
      None
  in
  rj "S10f.1" (request host "m" (jobj []));
  st "S10f.1" host;
  do_shutdown "S10f" host recvlog

let s11 () =
  let host, recvlog =
    spawn_scen "S11"
      {|R
EBIG 1500 a
E END
>{"id":1,"result":1}
R
EBIG 600 b
>{"id":2,"result":2}
R
E early
S 250
>{"id":3,"result":3}
R
EBIG 9000 c
>{"id":4,"result":4}
R
|}
      None
  in
  rj "S11.1" (request host "m" (jobj []));
  st "S11.1" host;
  rj "S11.2" (request host "m" (jobj []));
  st "S11.2" host;
  rj "S11.3" (request host "m" (jobj []));
  st "S11.3" host;
  rj "S11.4" (request host "m" (jobj []));
  st "S11.4" host;
  do_shutdown "S11" host recvlog

let s12 () =
  let host, recvlog =
    spawn_scen "S12"
      {|R
>>{"id":1,"res
S 60
>ult":"split"}
R
>>{"id":2,"result":"a"}\n{"id":3,"res
S 60
>ult":"b"}
R
R
>  {"id":4,/*c*/"result":"jsonc",}\r
R
>\xef\xbb\xbf{"id":5,"result":"bom"}
R
>{"id":6,"result":"a\x01b"}
>{"id":6,"result":"clean"}
R
|}
      None
  in
  rj "S12.1" (request host "m" (jobj []));
  st "S12.1" host;
  rj "S12.2" (request host "m" (jobj []));
  st "S12.2" host;
  rj "S12.3" (request host "m" (jobj []));
  st "S12.3" host;
  rj "S12.4" (request host "m" (jobj []));
  rj "S12.5" (request host "m" (jobj []));
  rj "S12.6" (request host "m" (jobj []));
  st "S12.6" host;
  do_shutdown "S12" host recvlog

let s13a () =
  let host, recvlog =
    spawn_scen "S13a"
      {|R
BIG 16777216 y
>>\n{"id":1,"result":"after"}\n
R
|}
      None
  in
  rj "S13a.1" (request host "m" (jobj []));
  st "S13a.1" host;
  do_shutdown "S13a" host recvlog

let s13b () =
  let host, recvlog =
    spawn_scen "S13b"
      {|R
BIG 16777217 x
X 0
|}
      None
  in
  rj "S13b.1" (request host "m" (jobj []));
  st "S13b.1" host;
  do_shutdown "S13b" host recvlog

let s13c () =
  let host, recvlog =
    spawn_scen "S13c"
      {|R
BIG 16777216 z
>>z\n{"id":1,"result":"bigline"}\n
R
|}
      None
  in
  rj "S13c.1" (request host "m" (jobj []));
  st "S13c.1" host;
  do_shutdown "S13c" host recvlog

let s14 () =
  let host, recvlog =
    spawn_scen "S14"
      {|R
>{"id":1,"result":{"id":"plug-one","hooks":[{"domain":"tool","name":"execute.before","providerID":"p1"},{"domain":"tool","name":"execute.after"},{"domain":"session","name":"prompt","providerID":42},{"domain":"bogus","name":"prompt"},{"domain":"tool","name":"bogus"},{"domain":"aisdk","name":"sdk","providerID":"prov"},{"name":"prompt"},{"domain":"session"},"notobject",{"domain":5,"name":"prompt"},{"domain":"push","name":"send","providerID":""}],"tools":[{"name":"t1","description":"d1","input":{"type":"object"},"async":true,"native":{"x":1},"freeform":{"type":"text","field":"body"}},{"name":"t2","input":null,"async":false,"native":"str","freeform":{"type":"lark","grammar":"G"}},{"name":"t3","description":7,"input":[1],"async":"yes","native":null,"freeform":{"type":"regex","pattern":"P","field":3}},{"name":"t4","freeform":{"type":"lark"}},{"name":"t5","freeform":{"type":"regex"}},{"name":"t6","freeform":{"type":"bogus","field":"f"}},{"name":"t7","freeform":"text"},{"name":"t8","freeform":null},{"description":"noname"},42,{"name":"t9","freeform":{"type":"text"}},{"name":"t10","freeform":{"type":"lark","grammar":"G2","field":"fld"},"native":{}}],"rpcs":["r1",5,"r2",null,"r3"],"commands":[{"name":"c1","description":"cd"},{"name":"c2"},{"name":"c3","description":9},{"description":"x"}],"transforms":{"a":1},"artifactProviders":[{"id":"a1","name":"A One","capabilities":["read","write",3],"audiences":["local"],"defaultAudience":"remote","prompt":"P1","hasRead":true},{"id":"a2"},{"name":"noid"},{"id":"a3","capabilities":"nope","audiences":[1,2],"hasRead":"yes","defaultAudience":5,"prompt":null},"junk"],"artifactDefault":"a1","vcsProviders":[{"id":"v1","name":"V1","hasInit":true,"hasBase":false},{"id":"v2","hasInit":"x"},{"name":"x"}],"vcsDefault":"v1","worktreeProviders":[{"id":"w1"}],"worktreeDefault":7}}
R
|}
      None
  in
  (match
     load host ~path:"plug1" ~options:(jobj [ ("o", jnum "1") ])
       ~location:(jobj [ ("dir", jstr "/x") ])
       ~state:(jarr [ jnum "1"; jnum "2" ])
   with
   | Error e -> Printf.printf "LD S14.1 err %s\n" (canon e)
   | Ok loaded ->
       ld "S14.1" loaded;
       apply_artifact_reload loaded
         (Json.parse_exn
            "{\"artifactProviders\":[{\"id\":\"a9\",\"name\":\"Nine\"}],\"artifactDefault\":\"a9\"}");
       ld "S14.2" loaded;
       apply_artifact_reload loaded (Json.parse_exn "{}");
       ld "S14.3" loaded;
       apply_callback_reload loaded "vcs"
         (Json.parse_exn
            "{\"vcsProviders\":[{\"id\":\"v9\"}],\"vcsDefault\":\"v9\"}");
       ld "S14.4" loaded;
       apply_callback_reload loaded "vcs"
         (Json.parse_exn "{\"vcsDefault\":\"zzz\"}");
       ld "S14.5" loaded;
       apply_callback_reload loaded "worktree"
         (Json.parse_exn
            "{\"worktreeProviders\":[],\"worktreeDefault\":\"w0\"}");
       ld "S14.6" loaded;
       apply_callback_reload loaded "foo"
         (Json.parse_exn
            "{\"fooProviders\":[{\"id\":\"f1\"}],\"worktreeProviders\":[{\"id\":\"w7\",\"name\":\"W7\"}],\"worktreeDefault\":\"w7\",\"vcsProviders\":[{\"id\":\"vx\"}]}");
       ld "S14.7" loaded;
       apply_callback_reload loaded "foo"
         (Json.parse_exn "{\"worktreeProviders\":[{\"id\":\"w8\"}]}");
       ld "S14.8" loaded;
       apply_callback_reload loaded "vcs"
         (Json.parse_exn "{\"vcsProviders\":\"notarray\",\"vcsDefault\":3}");
       ld "S14.9" loaded);
  st "S14.9" host;
  do_shutdown "S14" host recvlog

let s15 () =
  let host, recvlog =
    spawn_scen "S15"
      {|R
>{"id":1,"result":{"hooks":[]}}
R
>{"id":2,"result":{"id":42}}
R
>{"id":3,"result":[1,2]}
R
>{"id":4,"error":"load boom"}
R
>{"id":5,"result":{"id":"min"}}
R
>{"id":6,"result":{"id":"t2","transforms":[1,{"x":"y"}],"hooks":"nope","tools":{},"rpcs":"x","commands":null,"artifactProviders":{},"vcsProviders":null}}
R
|}
      None
  in
  (match load host ~path:"nope" with
   | Ok _ -> Printf.printf "LD S15.1 ok\n"
   | Error e -> Printf.printf "LD S15.1 err %s\n" (canon e));
  st "S15.1" host;
  (match load host ~path:"plugdir" with
   | Ok _ -> Printf.printf "LD S15.2 ok\n"
   | Error e -> Printf.printf "LD S15.2 err %s\n" (canon e));
  (match load host ~path:"plug1" with
   | Ok _ -> Printf.printf "LD S15.3 ok\n"
   | Error e -> Printf.printf "LD S15.3 err %s\n" (canon e));
  (match load host ~path:"plug1" with
   | Ok _ -> Printf.printf "LD S15.4 ok\n"
   | Error e -> Printf.printf "LD S15.4 err %s\n" (canon e));
  (match load host ~path:"plug1" with
   | Ok _ -> Printf.printf "LD S15.5 ok\n"
   | Error e -> Printf.printf "LD S15.5 err %s\n" (canon e));
  (match load host ~path:"plug1" with
   | Ok loaded -> ld "S15.6" loaded
   | Error e -> Printf.printf "LD S15.6 err %s\n" (canon e));
  (match load host ~path:"plug1" with
   | Ok loaded -> ld "S15.7" loaded
   | Error e -> Printf.printf "LD S15.7 err %s\n" (canon e));
  st "S15.7" host;
  do_shutdown "S15" host recvlog

let s16 () =
  let host, recvlog =
    spawn_scen "S16"
      {|R
>{"id":1,"result":{"mutated":true}}
R
>{"id":2,"error":"hook fail"}
R
>{"id":3,"result":"toolres"}
R
>{"id":4,"result":null}
R
>{"id":5,"result":{"anything":1}}
R
>{"id":6,"error":"not found: xyz"}
R
>{"id":7,"result":{"ok":1}}
R
>{"id":8,"result":{}}
R
>{"id":9,"error":"disp fail"}
R
>{"id":10,"error":"ping fail"}
R
>{"id":11,"result":0}
R
>{"id":12,"error":"emit fail"}
R
|}
      None
  in
  rj "S16.1"
    (trigger_hook ~provider_id:"p1" host ~plugin_id:"pl" ~domain:"tool"
       ~name:"execute.before" (jobj [ ("e", jnum "1") ]));
  rj "S16.2"
    (trigger_hook host ~plugin_id:"pl" ~domain:"session" ~name:"prompt"
       (jobj []));
  rj "S16.3"
    (call_tool ~context:(jobj [ ("ctx", jnum "1") ]) host ~plugin_id:"pl"
       ~name:"t1" ~input:(jobj [ ("x", jstr "y") ]));
  rj "S16.4" (call_tool host ~plugin_id:"pl" ~name:"t2" ~input:Json.Null);
  ru "S16.5"
    (command_execute host ~plugin_id:"pl" ~name:"c1"
       ~invocation:(jobj [ ("args", jarr []) ]));
  ru "S16.6"
    (command_execute host ~plugin_id:"pl" ~name:"nope" ~invocation:(jobj []));
  rj "S16.7"
    (artifact_call host ~plugin_id:"pl" ~provider_id:"a1" ~op:"read"
       ~input:(jobj [ ("path", jstr "/f") ]));
  ru "S16.8" (dispose host ~plugin_id:"pl");
  ru "S16.9" (dispose host ~plugin_id:"pl");
  ru "S16.10" (ping host);
  ru "S16.11" (emit_event host (jobj [ ("type", jstr "x") ]));
  ru "S16.12" (emit_event host (jobj []));
  st "S16.12" host;
  do_shutdown "S16" host recvlog

let s17 () =
  let host, recvlog =
    spawn_scen "S17"
      {|R
>{"id":1,"result":"v1"}
R
>{"id":2,"result":"v2"}
R
>{"id":3,"result":"w3"}
R
>{"id":4,"result":"w4"}
R
>{"id":5,"result":"w5"}
R
>{"id":6,"result":"w6"}
R
>{"id":7,"result":"w7"}
R
>{"id":8,"result":"w8"}
R
S 600
>{"id":9,"result":"v9late"}
R
>{"id":10,"result":"p10"}
R
|}
      None
  in
  rj "S17.1" (vcs_call host ~plugin_id:"pl" ~provider_id:"v1" ~op:"init" ~input:(jobj []));
  rj "S17.2" (vcs_call ~timeout_ms:100 host ~plugin_id:"pl" ~provider_id:"v1" ~op:"base" ~input:(jobj []));
  rj "S17.3" (worktree_call ~timeout_ms:50 host ~plugin_id:"pl" ~provider_id:"w1" ~op:"init" ~input:(jobj []));
  rj "S17.4" (worktree_call ~timeout_ms:30 host ~plugin_id:"pl" ~provider_id:"w1" ~op:"init" ~input:(jobj []));
  rj "S17.5" (worktree_call ~timeout_ms:51 host ~plugin_id:"pl" ~provider_id:"w1" ~op:"init" ~input:(jobj []));
  rj "S17.6" (worktree_call ~timeout_ms:52 host ~plugin_id:"pl" ~provider_id:"w1" ~op:"init" ~input:(jobj []));
  rj "S17.7" (vcs_call ~timeout_ms:0 host ~plugin_id:"pl" ~provider_id:"v1" ~op:"init" ~input:(jobj []));
  st "S17.7" host;
  settle ();
  rj "S17.8" (vcs_call ~timeout_ms:5000 host ~plugin_id:"pl" ~provider_id:"v1" ~op:"init" ~input:(jobj []));
  st "S17.8" host;
  rj "S17.9" (vcs_call ~timeout_ms:150 host ~plugin_id:"pl" ~provider_id:"v1" ~op:"init" ~input:(jobj []));
  st "S17.9" host;
  ru "S17.10" (ping ~timeout_ms:5000 host);
  st "S17.10" host;
  do_shutdown "S17" host recvlog

let s18 () =
  let host, recvlog =
    spawn_scen "S18"
      {|R
>{"id":1,"result":{"ok":true,"result":{"v":1}}}
R
>{"id":2,"result":{"ok":true}}
R
>{"id":3,"result":{"ok":false,"failure":{"type":"rpc.method_not_found","message":"no method","data":{"m":"x"}}}}
R
>{"id":4,"result":{"ok":false,"failure":{}}}
R
>{"id":5,"result":{"ok":false}}
R
>{"id":6,"result":{}}
R
>{"id":7,"result":{"ok":"true","result":1,"failure":{"type":"t7","message":"m7","data":null}}}
R
>{"id":8,"result":{"ok":1,"failure":"str"}}
R
>{"id":9,"result":{"ok":true,"result":null,"failure":{"type":"x"}}}
R
>{"id":10,"error":"transport boom"}
R
S 600
>{"id":11,"result":{"ok":true,"result":"late"}}
R
>{"id":12,"result":{}}
R
|}
      None
  in
  rr "S18.1" (rpc_call host ~rpc_id:"r1" ~method_name:"m1" ~input:(jobj []));
  rr "S18.2" (rpc_call host ~rpc_id:"r1" ~method_name:"m2" ~input:(jobj []));
  rr "S18.3" (rpc_call host ~rpc_id:"r1" ~method_name:"m3" ~input:(jobj []));
  rr "S18.4" (rpc_call host ~rpc_id:"r1" ~method_name:"m4" ~input:(jobj []));
  rr "S18.5" (rpc_call host ~rpc_id:"r1" ~method_name:"m5" ~input:(jobj []));
  rr "S18.6" (rpc_call host ~rpc_id:"r1" ~method_name:"m6" ~input:(jobj []));
  rr "S18.7" (rpc_call host ~rpc_id:"r1" ~method_name:"m7" ~input:(jobj []));
  rr "S18.8" (rpc_call host ~rpc_id:"r1" ~method_name:"m8" ~input:(jobj []));
  rr "S18.9" (rpc_call host ~rpc_id:"r1" ~method_name:"m9" ~input:(jobj []));
  rr "S18.10" (rpc_call host ~rpc_id:"r1" ~method_name:"m10" ~input:(jobj []));
  rr "S18.11" (rpc_call ~timeout_ms:150 host ~rpc_id:"r1" ~method_name:"m11" ~input:(jobj []));
  st "S18.11" host;
  settle ();
  ru "S18.12" (ping ~timeout_ms:5000 host);
  st "S18.12" host;
  do_shutdown "S18" host recvlog

let s19a () =
  let host, recvlog =
    spawn_scen "S19a"
      {|R
>{"event":"e1"}
>{"id":1,"result":1}
R
|}
      None
  in
  rj "S19a.1" (request host "m" (jobj []));
  st "S19a.1" host;
  do_shutdown "S19a" host recvlog;
  ev "S19a.2" host;
  rj "S19a.3" (request host "m" (jobj []));
  ru "S19a.4" (ping host);
  (match load host ~path:"nope" with
   | Ok _ -> Printf.printf "LD S19a.5 ok\n"
   | Error e -> Printf.printf "LD S19a.5 err %s\n" (canon e));
  (match load host ~path:"plug1" with
   | Ok _ -> Printf.printf "LD S19a.6 ok\n"
   | Error e -> Printf.printf "LD S19a.6 err %s\n" (canon e));
  st "S19a.6" host;
  let t0 = Unix.gettimeofday () in
  shutdown host;
  let elapsed = Unix.gettimeofday () -. t0 in
  Printf.printf "SD S19a2 %s eofm=%d\n"
    (if elapsed >= 2.5 then "killed" else "noop")
    (if Sys.file_exists (recvlog ^ ".eof") then 1 else 0);
  ev "S19a.7" host

let s19b () =
  let host, recvlog = spawn_scen "S19b" {|S 10000
|} None in
  do_shutdown "S19b" host recvlog;
  rj "S19b.1" (request host "m" (jobj []))

let s19c () =
  let host, recvlog =
    spawn_scen "S19c"
      {|R
>{"id":1,"result":1}
E late
R
|}
      None
  in
  rj "S19c.1" (request host "m" (jobj []));
  st "S19c.1" host;
  do_shutdown "S19c" host recvlog

let s19d () =
  let host, recvlog = spawn_scen "S19d" {|X 5
|} None in
  rj "S19d.1" (request host "m" (jobj []));
  do_shutdown "S19d" host recvlog

let s20a () =
  (match spawn_program ~program:"/nonexistent/plug-xyz" ~args:[] () with
   | Error e -> Printf.printf "SP S20a err %s\n" (canon e)
   | Ok host ->
       Printf.printf "SP S20a ok pid>0 args=%s\n"
         (Filename.basename "/nonexistent/plug-xyz");
       rj "S20a.1" (request host "m" (jobj []));
       st "S20a.1" host;
       do_shutdown "S20a" host "recv_S20a.log")

let s20b () =
  remove_if_exists "recv_builtin.log";
  remove_if_exists "recv_builtin.log.eof";
  remove_if_exists "recv_builtin.log.args";
  (match spawn_ocaml ~program:fake_path () with
   | Error e -> Printf.printf "SP S20b err %s\n" (canon e)
   | Ok host ->
       Printf.printf "SP S20b ok pid>0 args=%s\n" (Filename.basename fake_path);
       ru "S20b.1" (ping host);
       st "S20b.1" host;
       do_shutdown "S20b" host "recv_builtin.log")

let manual_host ~stdin ~stdout ~stderr ~pid : host =
  {
    runtime = Ocaml;
    on_reverse = None;
    events = [];
    stashed = [];
    pid;
    stdin;
    stdout;
    stderr;
    buffer = "";
    stderr_tail = "";
    next_id = 1;
    closed = false;
  }

let fork_exited () =
  match Unix.fork () with 0 -> Unix._exit 0 | pid -> pid

let s21a () =
  let host, recvlog =
    spawn_scen "S21a"
      {|R
>{"id":1,"result":"never"}
R
|}
      None
  in
  (* Close stdin too: the request's writer thread then
     fails deterministically instead of racing the EBADF
     select path (the plugin sees stdin EOF and exits,
     so the outbound frame count is 0 on both sides). *)
  Unix.close host.stdin;
  Unix.close host.stdout;
  rj "S21a.1" (request host "m" (jobj []));
  st "S21a.1" host;
  do_shutdown "S21a" host recvlog

let s21b () =
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stderr_r, stderr_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock stderr_r;
  let dir_fd = Unix.openfile "." [ Unix.O_RDONLY ] 0 in
  let pid = fork_exited () in
  let host = manual_host ~stdin:stdin_w ~stdout:dir_fd ~stderr:stderr_r ~pid in
  Printf.printf "SP S21b ok pid>0 args=manual\n";
  rj "S21b.1" (request host "m" (jobj []));
  st "S21b.1" host;
  do_shutdown "S21b" host "recv_S21b.log";
  Unix.close stdin_r;
  Unix.close stderr_w

let s21c () =
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  let dir_fd = Unix.openfile "." [ Unix.O_RDONLY ] 0 in
  write_all stdout_w "{\"id\":1,\"result\":\"direrr\"}\n";
  let pid = fork_exited () in
  let host = manual_host ~stdin:stdin_w ~stdout:stdout_r ~stderr:dir_fd ~pid in
  Printf.printf "SP S21c ok pid>0 args=manual\n";
  rj "S21c.1" (request host "m" (jobj []));
  st "S21c.1" host;
  do_shutdown "S21c" host "recv_S21c.log";
  Unix.close stdin_r;
  Unix.close stdout_w

let s21d () =
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  let stderr_r, stderr_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock stderr_r;
  write_all stderr_w "taildata\n";
  Unix.close stderr_w;
  Unix.close stdout_w;
  let pid = fork_exited () in
  let host = manual_host ~stdin:stdin_w ~stdout:stdout_r ~stderr:stderr_r ~pid in
  Printf.printf "SP S21d ok pid>0 args=manual\n";
  rj "S21d.1" (request host "m" (jobj []));
  st "S21d.1" host;
  do_shutdown "S21d" host "recv_S21d.log";
  Unix.close stdin_r

let s22 () =
  let host, recvlog =
    spawn_scen "S22"
      {|R
>{"id":1,"result":[1.50e3,-0,0.1e-9,123456789012345678901234567890,1E+2,0.000]}
R
>{"id":2,"result":"a\\u0041b\\u00e9\\ud83d\\ude00\\u0000\\u001f\\"\\\\\\/\\b\\f\\n\\r\\t"}
R
>{"id":3,"result":"\\ud800x\\udc00\\ud800\\ud800\\udc00"}
R
>{"id":4,"result":"\\ud800\\u0041"}
R
>{"id":5,"result":"\\q"}
>{"id":5,"result":01}
>{"id":5,"result":1.}
>{"id":5,"result":+1}
>{"id":5,"result":.5}
>{"id":5,"result":1e}
>{"id":5,"result":"ok"}
R
>{"id":7,"id":6,"result":"dup"}
R
>{"id":7,"result":"a","result":"b"}
R
>{"id":8,"id":9,"result":"x"}
>{"id":8,"result":"y"}
R
DEEP 512 9
R
DEEP 513 10
>{"id":10,"result":"shallow"}
R
DEEPOBJ 100 11
R
|}
      None
  in
  rj "S22.1" (request host "m" (jobj []));
  rj "S22.2" (request host "m" (jobj []));
  rj "S22.3" (request host "m" (jobj []));
  rj "S22.4" (request host "m" (jobj []));
  rj "S22.5" (request host "m" (jobj []));
  rj "S22.6" (request host "m" (jobj []));
  rj "S22.7" (request host "m" (jobj []));
  rj "S22.8" (request host "m" (jobj []));
  st "S22.8" host;
  (* G206: settle between back-to-back requests so the writer
     threads land frames in request order even under load. *)
  settle ();
  rj "S22.9" (request host "m" (jobj []));
  settle ();
  rj "S22.10" (request host "m" (jobj []));
  settle ();
  rj "S22.11" (request host "m" (jobj []));
  st "S22.11" host;
  do_shutdown "S22" host recvlog

let s23 () =
  let host, recvlog =
    spawn_scen "S23"
      {|R
>{"id":1,"result":"big-ok"}
R
>{"reverse_id":"L1","method":"storage.get","params":{"k":"v"}}
R
>{"id":2,"result":{"id":"loaded2"}}
R
|}
      (Some std_handler_entries)
  in
  rj "S23.1"
    (call_tool host ~plugin_id:"pl" ~name:"big"
       ~input:(Json.String (String.make 100000 'q')));
  st "S23.1" host;
  (match load host ~path:"plug1" with
   | Ok loaded -> ld "S23.2" loaded
   | Error e -> Printf.printf "LD S23.2 err %s\n" (canon e));
  st "S23.2" host;
  do_shutdown "S23" host recvlog

let s24 () =
  let host, recvlog =
    spawn_scen "S24"
      {|R
>{"id":1,"error":"e1","result":5}
R
>{"id":2,"error":null,"result":5}
R
>{"id":3,"error":false,"result":6}
R
>{"id":4,"error":{"code":1},"result":7}
R
>{"id":5,"error":["x"],"result":8}
R
>{"id":7,"error":"stashed-err"}
>{"id":6,"result":6}
R
R
|}
      None
  in
  rj "S24.1" (request host "m" (jobj []));
  rj "S24.2" (request host "m" (jobj []));
  rj "S24.3" (request host "m" (jobj []));
  rj "S24.4" (request host "m" (jobj []));
  rj "S24.5" (request host "m" (jobj []));
  rj "S24.6" (request host "m" (jobj []));
  st "S24.6" host;
  rj "S24.7" (request host "m" (jobj []));
  st "S24.7" host;
  settle ();
  do_shutdown "S24" host recvlog

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  write_file "plug1" "";
  (try Unix.mkdir "plugdir" 0o755 with Unix.Unix_error _ -> ());
  Printf.printf "RT %s\n" (runtime_name Ocaml);
  s01 ();
  s02 ();
  s03 ();
  s04 ();
  s05 ();
  s06 ();
  s06b ();
  s07 ();
  s08 ();
  s09 ();
  s10a ();
  s10b ();
  s10c ();
  s10d ();
  s10e ();
  s10f ();
  s11 ();
  s12 ();
  s13a ();
  s13b ();
  s13c ();
  s14 ();
  s15 ();
  s16 ();
  s17 ();
  s18 ();
  s19a ();
  s19b ();
  s19c ();
  s19d ();
  s20a ();
  s20b ();
  s21a ();
  s21b ();
  s21c ();
  s21d ();
  s22 ();
  s23 ();
  s24 ();
  flush stdout
