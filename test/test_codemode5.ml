(* gap16 codemode residual: catalog instructions entry, fetch
   opencode: shell permission, Bun.file permission wiring, URL IDNA. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let handler =
  { Codemode_exec.call_tool = (fun _ _ -> Ok Message.Null); agents = None }

let value_of = function
  | Codemode_exec.Success { value; _ } -> value
  | Codemode_exec.Failure { error; _ } ->
      failwith ("expected success: " ^ error.kind ^ " " ^ error.message)

let tool name pinned =
  Codemode.Tool
    {
      Codemode.name;
      description = "Does " ^ name ^ ".";
      signature = "tools." ^ name ^ "(): Promise<void>";
      pinned;
      order = 0;
    }

let () =
  (* ---- catalog instructions entry (core/codemode) ---- *)
  let inventory = [ tool "read" true; tool "write" false ] in
  let source = Codemode.instructions_source (Some inventory) in
  check "instructions key" (source.Instructions.source_key = "core/codemode");
  let observed = source.Instructions.read () in
  let value =
    match observed with
    | Instructions.Observed_value value -> value
    | _ -> failwith "expected observed catalog"
  in
  (match Codemode.catalog_of_json value with
  | Some catalog ->
      check "codec round trip"
        (Codemode.catalog_to_json catalog = value
        && contains (Codemode.render_catalog catalog) "tools.read()")
  | None -> failwith "catalog codec");
  (match source.Instructions.initial value with
  | Some text -> check "initial render" (contains text "# Code Mode")
  | None -> failwith "initial render");
  let changed_value =
    match
      (Codemode.instructions_source (Some [ tool "read" true ]))
        .Instructions.read ()
    with
    | Instructions.Observed_value value -> value
    | _ -> failwith "expected changed catalog"
  in
  (match source.Instructions.changed value changed_value with
  | Some text ->
      check "changed diff" (contains text "Code Mode catalog updated.")
  | None -> failwith "changed diff");
  check "unchanged diff none"
    (source.Instructions.changed value value = None);
  (match source.Instructions.removed value with
  | Some text -> check "removed text" (text = Codemode.removed_text)
  | None -> failwith "removed text");
  let removed_source = Codemode.instructions_source None in
  check "no inventory removed"
    (removed_source.Instructions.read () = Instructions.Observed_removed);
  (* execute description carries no catalog *)
  let definition = Codemode_exec.definition () in
  check "definition no catalog"
    (not (contains definition.description "# Code Mode"));

  (* ---- guest: URL IDNA + Bun.file permission + fetch opencode: ---- *)
  let dir = Filename.temp_file "codemode5" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let file = Filename.concat dir "note.txt" in
  let oc = open_out file in
  output_string oc "hello";
  close_out oc;
  let denied = ref [] in
  let host =
    Codemode_exec.spawn ~entries:[] ~handler
      ~api:(fun _url -> Ok (Message.String "{\"ok\":true}"))
      ()
  in
  Codemode_exec.set_file_authorize host (fun ~action ~path ->
      if List.mem path !denied then Error ("Permission denied: " ^ action)
      else Ok ());
  let api_calls = ref [] in
  Codemode_exec.set_fetch_permission host
    ~authorize:(fun ~url:_ ~save:_ -> Ok ())
    ~assert_not_denied:(fun ~url:_ ~redirected_from:_ -> Ok ())
    ~api_authorize:(fun ~url:_ ~method_ ~path ->
      api_calls := (method_, path) :: !api_calls;
      if method_ = "DELETE" then
        Error "The user rejected fetching opencode:///api/session: no"
      else Ok ())
    ();
  let full = { Codemode.plain_mode with full = true } in
  let run code =
    value_of (Codemode_exec.execute host ~session_id:"ses_5" ~mode:full code)
  in
  check "idna hostname"
    (run "return new URL('https://münchen.de/p').hostname"
    = Message.String "xn--mnchen-3ya.de");
  check "idna href"
    (run "return new URL('https://bücher.example/').href"
    = Message.String "https://xn--bcher-kva.example/");
  check "idna setter"
    (run
       "const u = new URL('https://a.b/'); u.hostname = 'münchen.de'; \
        return u.href"
    = Message.String "https://xn--mnchen-3ya.de/");
  check "idna percent host"
    (run "return new URL('https://%6d%C3%BCnchen.de/').hostname"
    = Message.String "xn--mnchen-3ya.de");
  check "bun file read allowed"
    (run (Printf.sprintf "return await Bun.file(%S).text()" file)
    = Message.String "hello");
  denied := [ file ];
  check "bun file read denied"
    (run
       (Printf.sprintf
          "try { await Bun.file(%S).text(); return 'allowed' } catch (e) \
           { return e.message }"
          file)
    = Message.String "Permission denied: read");
  check "bun write denied"
    (run
       (Printf.sprintf
          "try { await Bun.write(%S, 'x'); return 'allowed' } catch (e) \
           { return e.message }"
          file)
    = Message.String "Permission denied: edit");
  denied := [];
  check "bun write allowed"
    (run
       (Printf.sprintf
          "const n = await Bun.write(%S, 'bye'); return n + '|' + await \
           Bun.file(%S).text()"
          file file)
    = Message.String "3|bye");
  check "fetch opencode allowed"
    (run
       "const r = await fetch('opencode:///api/session'); return r.status + \
        '|' + await r.text()"
    = Message.String "200|{\"ok\":true}");
  check "fetch opencode shell resource"
    (!api_calls = [ ("GET", "/api/session") ]);
  check "fetch opencode denied"
    (run
       "try { await fetch('opencode:///api/session', { method: 'DELETE' \
        }); return 'allowed' } catch (e) { return e.message }"
    = Message.String
        "The user rejected fetching opencode:///api/session: no");
  Codemode_exec.shutdown host;
  print_endline "test_codemode5 ok"
