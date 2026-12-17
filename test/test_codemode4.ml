(* gap14 codemode remaining: fetch permission/redirect hops,
   Bun.file size/type/slice/stat, Glob scanSync/options, URL subset,
   catalog pinned rendering wiring. *)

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
  {
    Codemode_exec.call_tool = (fun _ _ -> Ok Message.Null);
    agents = None;
  }

let value_of = function
  | Codemode_exec.Success { value; _ } -> value
  | Codemode_exec.Failure { error; _ } ->
      failwith ("expected success: " ^ error.kind ^ " " ^ error.message)

let () =
  (* ---- pure fetch decisions ---- *)
  check "strip fragment"
    (Codemode_fetch.strip_fragment "https://a.b/c#d" = "https://a.b/c");
  check "file refused"
    (Codemode_fetch.validate_initial "file:///etc/passwd"
    = Error "fetch cannot be used for filesystem access.");
  check "credentials refused"
    (match Codemode_fetch.validate_initial "https://user@evil.com/" with
    | Error _ -> true
    | Ok _ -> false);
  check "redirect protocol"
    (match
       Codemode_fetch.validate_redirect ~from:"https://a.b/"
         "file:///etc/passwd"
     with
    | Error message -> contains message "file:"
    | Ok _ -> false);
  check "303 to get"
    (Codemode_fetch.redirected_method ~status:303 ~method_:"POST"
    = ("GET", true));
  check "307 keeps"
    (Codemode_fetch.redirected_method ~status:307 ~method_:"POST"
    = ("POST", false));
  check "origin"
    (Codemode_fetch.origin_of "https://user@a.b:8443/c"
    = "https://a.b:8443");

  (* ---- catalog pinned rendering ---- *)
  let entries =
    [
      Codemode_exec.entry ~path:"generate_image"
        ~description:"Generate an image."
        ~signature:"tools.generate_image(input: { prompt: string }): Promise<object>"
        ~pinned:true ();
      Codemode_exec.entry ~path:"read" ~description:"Read a file."
        ~signature:"tools.read(input: { path: string }): Promise<string>" ();
      Codemode_exec.entry ~path:"github.get_issue"
        ~description:"Get an issue."
        ~signature:"tools.github.get_issue(input: { id: number }): Promise<object>"
        ~namespace_description:[ "GitHub tools" ] ();
    ]
  in
  let catalog = Codemode_exec.catalog_text entries in
  check "catalog header" (contains catalog "# Code Mode");
  check "pinned signature listed"
    (contains catalog "tools.generate_image(input:");
  check "unpinned in other" (contains catalog "Other tools");
  check "namespace listed" (contains catalog "github");
  let definition = Codemode_exec.definition ~entries () in
  check "definition has no catalog"
    (not (contains definition.description "tools.generate_image(input:"));
  let tools =
    Runner_provider.model_tools ~image:true ()
  in
  let execute =
    List.find
      (fun (t : Provider_openai.tool) -> t.name = "execute")
      tools
  in
  check "model_tools execute has no catalog"
    (not (contains execute.description "generate_image"));

  (* ---- guest: URL / Bun.file / Glob (full mode) ---- *)
  let dir = Filename.temp_file "codemode4" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let file = Filename.concat dir "note.txt" in
  let oc = open_out file in
  output_string oc "hello world";
  close_out oc;
  Unix.mkdir (Filename.concat dir "sub") 0o755;
  let oc = open_out (Filename.concat dir "sub/a.ts") in
  output_string oc "export {}";
  close_out oc;
  let oc = open_out (Filename.concat dir ".hidden.ts") in
  output_string oc "x";
  close_out oc;
  let host = Codemode_exec.spawn ~entries ~handler () in
  let full = { Codemode.plain_mode with full = true } in
  let run code =
    value_of (Codemode_exec.execute host ~session_id:"ses_4" ~mode:full code)
  in
  check "url relative"
    (run "return new URL('../c?x=1#f', 'https://a.b:443/d/e').href"
    = Message.String "https://a.b/c?x=1#f");
  check "url parse/canParse"
    (run
       "return [URL.parse('nope'), URL.canParse('https://a.b'), \
        new URL('https://a.b/p?a=1').searchParams.get('a')].join('|')"
    = Message.String "|true|1");
  check "url setters"
    (run
       "const u = new URL('https://a.b/p'); u.searchParams.set('q', 'a b'); \
        u.hash = 'top'; return u.href"
    = Message.String "https://a.b/p?q=a+b#top");
  check "bun file size/type"
    (run
       (Printf.sprintf
          "const f = Bun.file(%S); return [f.size, f.type, f.name === %S].join('|')"
          file file)
    = Message.String "11|text/plain;charset=utf-8|true");
  check "bun file slice"
    (run
       (Printf.sprintf
          "const f = Bun.file(%S).slice(6); return [f.size, await f.text()].join('|')"
          file)
    = Message.String "5|world");
  check "bun file missing size"
    (run
       (Printf.sprintf "return Bun.file(%S).size"
          (Filename.concat dir "nope.txt"))
    = Message.Int 0);
  check "glob scanSync"
    (run
       (Printf.sprintf
          "return new Bun.Glob('**/*.ts').scanSync({ cwd: %S }).join(',')"
          dir)
    = Message.String "sub/a.ts");
  check "glob scanSync dot"
    (run
       (Printf.sprintf
          "return new Bun.Glob('**/*.ts').scanSync({ cwd: %S, dot: true }).sort().join(',')"
          dir)
    = Message.String ".hidden.ts,sub/a.ts");
  check "glob scan array"
    (run
       (Printf.sprintf
          "const files = await new Bun.Glob('*.txt').scan({ cwd: %S }); return files.join(',')"
          dir)
    = Message.String "note.txt");
  check "glob match braces"
    (run "return new Bun.Glob('*.{ts,js}').match('a.ts')"
    = Message.Bool true);

  (* ---- fetch permission + redirect hops (local server) ---- *)
  let port = 18931 in
  let server =
    Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0
  in
  Unix.setsockopt server Unix.SO_REUSEADDR true;
  Unix.bind server (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen server 8;
  let serve () =
    for _ = 1 to 3 do
      let client, _ = Unix.accept server in
      let buf = Bytes.create 4096 in
      let n = Unix.read client buf 0 4096 in
      let request = Bytes.sub_string buf 0 n in
      let response =
        if contains request "GET /redir" then
          "HTTP/1.1 302 Found\r\nLocation: /final\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
        else if contains request "GET /evil" then
          "HTTP/1.1 302 Found\r\nLocation: https://evil.example/x\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
        else
          "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"
      in
      ignore (Unix.write client (Bytes.of_string response) 0 (String.length response));
      Unix.close client
    done
  in
  let thread = Thread.create serve () in
  let authorized = ref [] in
  let checked = ref [] in
  Codemode_exec.set_fetch_permission host
    ~authorize:(fun ~url ~save:_ ->
      authorized := url :: !authorized;
      if contains url "denied" then Error "Permission denied: webfetch"
      else Ok ())
    ~assert_not_denied:(fun ~url ~redirected_from:_ ->
      checked := url :: !checked;
      if contains url "evil.example" then
        Error "Permission denied: webfetch"
      else Ok ())
    ();
  check "fetch redirect followed + checked"
    (run
       (Printf.sprintf
          "const r = await fetch('http://127.0.0.1:%d/redir'); return [r.status, r.redirected, await r.text()].join('|')"
          port)
    = Message.String "200|true|ok");
  check "fetch authorized initial" (List.length !authorized >= 1);
  check "fetch hop checked"
    (List.exists (fun url -> contains url "/final") !checked);
  (match
     Codemode_exec.execute host ~session_id:"ses_4" ~mode:full
       (Printf.sprintf "return await (await fetch('http://127.0.0.1:%d/evil')).text()" port)
   with
  | Codemode_exec.Failure { error; _ } ->
      check "evil hop denied" (contains error.message "Permission denied")
  | Codemode_exec.Success _ -> failwith "evil hop should be denied");
  (match
     Codemode_exec.execute host ~session_id:"ses_4" ~mode:full
       "return await (await fetch('file:///etc/passwd')).text()"
   with
  | Codemode_exec.Failure { error; _ } ->
      check "file fetch refused" (contains error.message "filesystem")
  | Codemode_exec.Success _ -> failwith "file fetch should fail");
  Thread.join thread;
  Unix.close server;
  Codemode_exec.shutdown host;
  print_endline "test_codemode4 ok"
