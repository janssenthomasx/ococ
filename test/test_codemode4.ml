(* gap14 codemode remaining: fetch permission/redirect pure
   decisions, catalog pinned rendering wiring. The JS guest surface
   (URL/Bun.file/Glob/fetch programs) is gone with the JS host:
   those programs get the migration error. *)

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

  (* ---- JS guest programs: migration error, never run ---- *)
  let host = Codemode_exec.spawn ~entries ~handler () in
  let full = { Codemode.plain_mode with full = true } in
  let migration name code =
    match Codemode_exec.execute host ~session_id:"ses_4" ~mode:full code with
    | Codemode_exec.Failure { error; _ } ->
        check name
          (contains error.message "JS/TS codemode program is not supported")
    | Codemode_exec.Success _ -> failwith (name ^ ": JS must not run")
  in
  migration "url guest migrates" "return new URL('https://a.b/x').pathname";
  migration "bun file guest migrates"
    "return await Bun.file('/tmp/note.txt').text()";
  migration "glob guest migrates"
    "return new Bun.Glob('*.txt').scanSync({ cwd: '/tmp' })";
  migration "fetch guest migrates"
    "const r = await fetch('https://a.b/'); return r.status";
  Codemode_exec.shutdown host;
  print_endline "test_codemode4 ok"
