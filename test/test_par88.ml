(* par88: web UI fixes from Astra's 0.1.33 report (group 64899).
   1. Long sessions: loadMessages took order=asc&limit=200 (the
      oldest 200), so the newest messages never showed on refresh.
      The newest page now loads order=desc and older pages prepend
      via cursor.next (the cursor carries the order; under desc,
      next walks towards older messages -- see the paging case in
      test_server_handlers).
   2. Model/agent dropdowns only applied at session creation; an
      existing session now switches via POST .../model and
      POST .../agent before the prompt is admitted.
   3. The permission banner renders metadata.files diffs
      (FileDiff.Info) when the ask carries them.
   Static assertions over web/assets, in the style of test_par69. *)

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i = i + m <= n && (String.sub haystack i m = needle || go (i + 1)) in
  m = 0 || go 0

let index_of haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    if i + m > n then None
    else if String.sub haystack i m = needle then Some i
    else go (i + 1)
  in
  go 0

(* Locate the web/ sources by walking up from the cwd (dune runs
   tests under _build/); None outside a checkout skips, as par69. *)
let find_web_root () =
  let rec up dir depth =
    let candidate = Filename.concat dir "web/index.html" in
    if Sys.file_exists candidate then Some (Filename.concat dir "web")
    else if depth = 0 then None
    else up (Filename.dirname dir) (depth - 1)
  in
  up (Sys.getcwd ()) 6

let read_file path =
  let channel = open_in_bin path in
  let body = really_input_string channel (in_channel_length channel) in
  close_in channel;
  body

let () =
  match find_web_root () with
  | None -> print_endline "test_par88 skipped (no web/ checkout)"
  | Some root ->
      let app_js = read_file (Filename.concat root "assets/app.js") in
      let app_css = read_file (Filename.concat root "assets/app.css") in
      let has name marker =
        assert_true (name ^ " [" ^ marker ^ "]") (contains app_js marker)
      in
      (* 1. newest page + older-page prepend *)
      has "newest page first" "/message?order=desc&limit=";
      assert_true "oldest-page load gone" (not (contains app_js "order=asc"));
      has "raw envelope keeps cursor" "{ raw: true }";
      has "api raw option" "if (raw) return body";
      has "older cursor tracked" "page?.cursor?.next";
      has "cursor page fetch" "&cursor=${encodeURIComponent(cursor)}";
      has "scroll-top trigger" "scrollTop < 240";
      has "prepend older page" "insertAdjacentHTML(\n      \"afterbegin\"";
      has "scroll position kept" "prevTop + (box.scrollHeight - prevHeight)";
      has "dedupe by id" "!known.has(m.id)";
      has "short page stops paging" "data.length >= PAGE_LIMIT && older.length > 0";
      has "full page gate on load" "state.hasOlder = data.length >= PAGE_LIMIT";
      has "no concurrent older loads" "state.loadingOlder";
      has "cursor bound to its session" "state.sessionId !== state.historySessionId";
      (* 2. model/agent switch before prompt on existing sessions *)
      has "model switch endpoint" "}/model`";
      has "model switch body" "body: { model }";
      has "agent switch endpoint" "}/agent`";
      has "agent switch body" "body: { agent }";
      has "compare against session model" "current.providerID !== model.providerID";
      has "compare against session agent" "session?.agent !== agent";
      has "local state updated after switch" "session.model = model";
      has "selectors follow open session" "syncSelectorsFromSession()";
      (match
         ( index_of app_js "await syncSessionSelection(sessionId)",
           index_of app_js "}/prompt`" )
       with
       | Some switch_at, Some prompt_at ->
           assert_true "switch runs before prompt" (switch_at < prompt_at)
       | _ -> failwith "switch/prompt call sites not found");
      (* 3. permission diff rendering *)
      has "metadata files read" "data.metadata?.files";
      has "empty files render nothing" "files.length === 0";
      has "patch text rendered" "file?.patch";
      has "additions shown" "file?.additions";
      has "deletions shown" "file?.deletions";
      has "diff lines escaped" "${esc(line)";
      has "added line class" "\"diff-add\"";
      has "deleted line class" "\"diff-del\"";
      has "banner includes diff" "${permissionDiffHtml(data)}";
      List.iter
        (fun marker ->
          assert_true ("app.css has " ^ marker) (contains app_css marker))
        [ ".banner .diff{"; ".banner .diff-line"; ".banner .diff-add";
          ".banner .diff-del"; ".banner .diff-hunk" ];
      print_endline "test_par88 ok"
