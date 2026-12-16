open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let allow _ = Ok ()

let write path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read path =
  let ic = open_in_bin path in
  let buf = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_channel buf ic 4096
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

let mock_curl =
  {|#!/bin/sh
printf '%s\n' "$@" >> "$MOCK_LOG"
url=""
for arg in "$@"; do url="$arg"; done
case "$url" in
  */hello)
    printf 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nhello' ;;
  */html)
    printf 'HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\n\r\n<h1>Hello</h1><p>world <strong>wide</strong> <a href="https://example.com/docs">docs</a></p><script>bad()</script><ul><li>one</li><li>two</li></ul><table><tr><th>Name</th><th>Value</th></tr><tr><td>a</td><td>1</td></tr></table>' ;;
  */redirect)
    printf 'HTTP/1.1 302 Found\r\nLocation: /target\r\nContent-Length: 0\r\n\r\n' ;;
  */target)
    printf 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nredirected' ;;
  */denied-redirect)
    printf 'HTTP/1.1 302 Found\r\nLocation: http://169.254.169.254/latest/meta-data\r\nContent-Length: 0\r\n\r\n' ;;
  */file-redirect)
    printf 'HTTP/1.1 301 Moved\r\nLocation: file:///etc/passwd\r\nContent-Length: 0\r\n\r\n' ;;
  *loop*)
    printf 'HTTP/1.1 307 Temporary Redirect\r\nLocation: %sx\r\nContent-Length: 0\r\n\r\n' "$url" ;;
  */cloudflare)
    count=0
    if [ -f "$MOCK_COUNT" ]; then count=$(cat "$MOCK_COUNT"); fi
    count=$((count + 1))
    printf '%s' "$count" > "$MOCK_COUNT"
    if [ "$count" -eq 1 ]; then
      printf 'HTTP/1.1 403 Forbidden\r\ncf-mitigated: challenge\r\nContent-Type: text/html\r\n\r\nchallenge'
    else
      printf 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nok'
    fi ;;
  */forbidden)
    printf 'HTTP/1.1 403 Forbidden\r\nContent-Type: text/plain\r\n\r\nforbidden' ;;
  */image)
    printf 'HTTP/1.1 200 OK\r\nContent-Type: image/png\r\n\r\npng' ;;
  */file)
    printf 'HTTP/1.1 200 OK\r\nContent-Type: application/pdf\r\n\r\npdf' ;;
  */declared)
    printf 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 5242881\r\n\r\nsmall' ;;
  */big)
    printf 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\n'
    head -c 5242881 /dev/zero | tr '\0' 'x' ;;
  */slow)
    sleep 2
    printf 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nslow' ;;
  *)
    printf 'HTTP/1.1 404 Not Found\r\nContent-Type: text/plain\r\n\r\nmissing' ;;
esac
|}

let () =
  let module F = Tool_web.Webfetch in
  let module S = Tool_web.Websearch in
  assert (F.name = "webfetch");
  assert (F.id = "opencode.tool.webfetch");
  assert (not F.codemode);
  assert (F.max_response_bytes = 5 * 1024 * 1024);
  assert (F.default_timeout_seconds = 30.);
  assert (F.max_timeout_seconds = 120.);
  assert (S.name = "websearch");
  assert (S.id = "opencode.tool.websearch");
  assert (contains (S.description ~year:2026 ()) "current year is 2026");
  (* Permission request: URL as written without fragment, site save. *)
  let request =
    F.permission_request
      { F.url = "https://Example.com/path#top"; format = F.Text; timeout = Some 4. }
  in
  assert (request.action = "webfetch");
  assert (request.resources = [ "https://Example.com/path" ]);
  assert (request.save = [ "https://Example.com"; "https://Example.com/*" ]);
  assert (List.assoc "format" request.metadata = "text");
  assert (List.assoc "timeout" request.metadata = "4");
  (* Mock curl fixture. *)
  let dir = Filename.temp_file "tool_web" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let curl = dir ^ "/curl" in
  write curl mock_curl;
  Unix.chmod curl 0o755;
  Unix.putenv "MOCK_LOG" (dir ^ "/args.log");
  Unix.putenv "MOCK_COUNT" (dir ^ "/count");
  let fetch ?(format = F.Markdown) ?timeout ?(assert_not_denied = allow) url =
    F.execute ~curl_path:curl ~authorize:allow ~assert_not_denied
      { F.url; format; timeout }
  in
  (* Plain fetch, headers passed to curl. *)
  (match fetch ~format:F.Text "https://example.com/hello" with
   | Ok result ->
       assert (result.output.content_type = "text/plain");
       assert (result.output.output = "hello");
       assert (result.content = "hello");
       assert (result.metadata_content_type = "text/plain")
   | Error message -> failwith message);
  let log = read (dir ^ "/args.log") in
  assert (contains log "Accept: text/plain;q=1.0");
  assert (contains log "Accept-Language: en-US,en;q=0.9");
  assert (contains log "OpenCode-User/1.0");
  assert (contains log "--max-redirs");
  (* HTML to markdown and text, active content omitted. *)
  (match fetch "https://example.com/html" with
   | Ok result ->
       assert (contains result.content "# Hello");
       assert (contains result.content "world **wide**");
       assert (contains result.content "[docs](https://example.com/docs)");
       assert (contains result.content "- one");
       assert (contains result.content "| Name | Value |");
       assert (contains result.content "| --- | --- |");
       assert (not (contains result.content "bad()"))
   | Error message -> failwith message);
  (match fetch ~format:F.Text "https://example.com/html" with
   | Ok result -> assert (contains result.content "Helloworld wide docs")
   | Error message -> failwith message);
  assert (
    F.extract_text_from_html "<h1>Hello</h1><p>world</p><script>bad()</script>"
    = "Helloworld");
  assert (
    F.convert_html_to_markdown
      "<h1>Hello</h1><p>world <strong>wide</strong> today</p>"
    = "# Hello\n\nworld **wide** today");
  (* Redirects checked without asking; denied target stops the chain. *)
  let checks = ref [] in
  (match
     fetch ~format:F.Text
       ~assert_not_denied:(fun request ->
         checks := request.Tool_web.resources :: !checks;
         Ok ())
       "https://example.com/redirect"
   with
   | Ok result -> assert (result.content = "redirected")
   | Error message -> failwith message);
  assert (!checks = [ [ "https://example.com/target" ] ]);
  (match
     fetch ~format:F.Text
       ~assert_not_denied:(fun _ -> Error "Permission denied: webfetch")
       "https://example.com/denied-redirect"
   with
   | Error message -> assert (message = "Permission denied: webfetch")
   | Ok _ -> assert false);
  (match fetch ~format:F.Text "https://example.com/file-redirect" with
   | Error message -> assert (message = "URL must use http:// or https://")
   | Ok _ -> assert false);
  (match fetch ~format:F.Text "https://example.com/loop" with
   | Error message ->
       assert (message = "Too many redirects (more than 10)")
   | Ok _ -> assert false);
  (* URL validation before permission/transport, timeout schema bounds. *)
  (match fetch ~format:F.Text "file:///etc/passwd" with
   | Error message -> assert (message = "URL must use http:// or https://")
   | Ok _ -> assert false);
  (match fetch ~format:F.Text "https://user@example.com/" with
   | Error message -> assert (message = "URL must not include credentials")
   | Ok _ -> assert false);
  (match fetch ~timeout:0. "https://example.com/hello" with
   | Error message -> assert (contains message "Invalid tool input")
   | Ok _ -> assert false);
  (match fetch ~timeout:121. "https://example.com/hello" with
   | Error message -> assert (contains message "Invalid tool input")
   | Ok _ -> assert false);
  (* Permission denial, status errors, Cloudflare retry. *)
  (match
     F.execute ~curl_path:curl
       ~authorize:(fun _ -> Error "Permission denied: webfetch")
       ~assert_not_denied:allow
       { F.url = "https://example.com/hello"; format = F.Text; timeout = None }
   with
   | Error message -> assert (message = "Permission denied: webfetch")
   | Ok _ -> assert false);
  (match fetch ~format:F.Text "https://example.com/forbidden" with
   | Error message ->
       assert (
         message
         = "StatusCode: non 2xx status code (403 GET \
            https://example.com/forbidden)")
   | Ok _ -> assert false);
  (match fetch ~format:F.Text "https://example.com/cloudflare" with
   | Ok result -> assert (result.content = "ok")
   | Error message -> failwith message);
  assert (contains (read (dir ^ "/args.log")) "User-Agent: opencode");
  (* Unsupported types and oversized bodies. *)
  (match fetch ~format:F.Html "https://example.com/image" with
   | Error message ->
       assert (message = "Unsupported fetched image content type: image/png")
   | Ok _ -> assert false);
  (match fetch ~format:F.Html "https://example.com/file" with
   | Error message ->
       assert (
         message = "Unsupported fetched file content type: application/pdf")
   | Ok _ -> assert false);
  List.iter
    (fun path ->
      match fetch ~format:F.Text ("https://example.com" ^ path) with
      | Error message ->
          assert (
            message = "Response too large (exceeds 5242880 byte limit)")
      | Ok _ -> assert false)
    [ "/declared"; "/big" ];
  (* Timeout. *)
  (match fetch ~format:F.Text ~timeout:1. "https://example.com/slow" with
   | Error message -> assert (message = "Request timed out")
   | Ok _ -> assert false);
  (* Websearch permission, output and model content. *)
  let request = S.permission_request { S.query = "ocaml" } in
  assert (request.action = "websearch");
  assert (request.resources = [ "ocaml" ]);
  assert (request.save = [ "*" ]);
  let hit =
    {
      S.url = "https://example.com/a";
      title = Some "Title";
      content = Some "Body";
      published = Some 0.;
    }
  in
  let search_ok ?provider_id ~query () =
    ignore (provider_id, query);
    Ok { S.provider_id = "exa"; results = [ hit ] }
  in
  (match S.execute ~authorize:allow ~search:search_ok { S.query = "ocaml" } with
   | Ok result ->
       assert (result.metadata_provider = "exa");
       assert (
         result.content
         = "## [Title](https://example.com/a)\n\
            Published: 1970-01-01T00:00:00.000Z\n\n\
            Body")
   | Error message -> failwith message);
  (match
     S.execute ~authorize:allow
       ~search:(fun ?provider_id:_ ~query:_ () ->
         Ok { S.provider_id = "exa"; results = [] })
       { S.query = "nothing" }
   with
   | Ok result -> assert (result.content = S.no_results)
   | Error message -> failwith message);
  (* Error mapping. *)
  let search_error error ?provider_id:_ ~query:_ () = Error error in
  let expect_error error expected =
    match
      S.execute ~authorize:allow ~search:(search_error error)
        { S.query = "ocaml" }
    with
    | Error message -> assert (message = expected)
    | Ok _ -> assert false
  in
  expect_error
    (S.Request { provider_id = "exa"; status = Some 429; mcp_message = None })
    "Web search rate limited (HTTP 429)";
  expect_error
    (S.Request { provider_id = "exa"; status = Some 401; mcp_message = None })
    "Web search authentication failed (HTTP 401)";
  expect_error
    (S.Request
       { provider_id = "opencode"; status = Some 402; mcp_message = None })
    S.hosted_payment_required;
  expect_error
    (S.Request { provider_id = "exa"; status = Some 500; mcp_message = None })
    "Web search request failed (HTTP 500)";
  expect_error
    (S.Request
       { provider_id = "exa"; status = None; mcp_message = Some "boom" })
    "Web search failed: boom";
  expect_error S.Disabled "Unable to search the web for ocaml";
  (* Provider-required consent flow. *)
  let calls = ref 0 in
  let persisted = ref [] in
  let flaky ?provider_id ~query () =
    ignore query;
    incr calls;
    if !calls = 1 then Error S.Provider_required
    else
      Ok
        {
          S.provider_id = Option.value provider_id ~default:"random-choice";
          results = [];
        }
  in
  (match
     S.execute ~authorize:allow ~search:flaky
       ~select_provider:(fun () -> Ok (S.Provider "exa"))
       ~persist_selection:(fun selection -> persisted := selection :: !persisted)
       { S.query = "ocaml" }
   with
   | Ok result -> assert (result.metadata_provider = "exa")
   | Error message -> failwith message);
  assert (!persisted = [ S.Provider "exa" ]);
  calls := 0;
  (match
     S.execute ~authorize:allow ~search:flaky
       ~select_provider:(fun () -> Ok S.Cancelled)
       { S.query = "ocaml" }
   with
   | Error message -> assert (message = "Web search cancelled")
   | Ok _ -> assert false);
  print_endline "test_tool_web ok"
