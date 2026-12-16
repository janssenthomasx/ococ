(* Branded HTML pages for local OAuth callback servers, aligned
   with opencode packages/core/src/oauth/page.ts. Fully
   self-contained, no external assets. The visual language mirrors
   the OpenCode app (OC-2 semantic tokens, logo geometry). *)

let escape_html value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&#39;"
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

let light_vars = "\n    --oc-bg: #f8f8f8;\n    --oc-card: #fcfcfc;\n    --oc-text-strong: #171717;\n    --oc-text-base: #6f6f6f;\n    --oc-text-weak: #8f8f8f;\n    --oc-border-weak: #e5e5e5;\n    --oc-icon-strong: #171717;\n    --oc-icon-base: #8f8f8f;\n    --oc-icon-weak: #dbdbdb;\n    --oc-success: #2dba26;\n    --oc-error: #ed4831;\n    --oc-detail-bg: #fff8f6;\n    --oc-detail-border: #fdc3b7;\n    --oc-shadow: 0 16px 48px -6px rgba(0,0,0,.10), 0 6px 12px -2px rgba(0,0,0,.05), 0 1px 2px rgba(0,0,0,.06);"

let dark_vars = "\n    --oc-bg: #101010;\n    --oc-card: #161616;\n    --oc-text-strong: rgba(255,255,255,.936);\n    --oc-text-base: rgba(255,255,255,.618);\n    --oc-text-weak: rgba(255,255,255,.422);\n    --oc-border-weak: #282828;\n    --oc-icon-strong: #ededed;\n    --oc-icon-base: #7e7e7e;\n    --oc-icon-weak: #343434;\n    --oc-success: #12c905;\n    --oc-error: #fc533a;\n    --oc-detail-bg: #28110c;\n    --oc-detail-border: #6a1206;\n    --oc-shadow: 0 16px 48px -6px rgba(0,0,0,.55), 0 6px 12px -2px rgba(0,0,0,.35), 0 1px 2px rgba(0,0,0,.4);"

let styles = "\n  :root { color-scheme: light dark;" ^ light_vars ^ "\n    --oc-font-sans: ui-sans-serif, system-ui, -apple-system, BlinkMacSystemFont, \"Segoe UI\", sans-serif;\n    --oc-font-mono: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, \"Liberation Mono\", \"Courier New\", monospace;\n  }\n  @media (prefers-color-scheme: dark) { :root:not([data-theme=\"light\"]) {" ^ dark_vars ^ " } }\n  :root[data-theme=\"dark\"] {" ^ dark_vars ^ " }\n  :root[data-theme=\"light\"] {" ^ light_vars ^ " }\n\n  * { box-sizing: border-box; }\n  html, body { margin: 0; height: 100%; }\n  body {\n    min-height: 100vh;\n    display: grid;\n    place-items: center;\n    padding: 24px;\n    background: var(--oc-bg);\n    color: var(--oc-text-base);\n    font-family: var(--oc-font-sans);\n    line-height: 1.5;\n    -webkit-font-smoothing: antialiased;\n    text-rendering: optimizeLegibility;\n  }\n  .card {\n    width: min(100%, 28rem);\n    padding: 2.25rem 2rem 1.75rem;\n    background: var(--oc-card);\n    border: 1px solid var(--oc-border-weak);\n    border-radius: 14px;\n    box-shadow: var(--oc-shadow);\n    text-align: center;\n  }\n  .brand { display: flex; justify-content: center; margin-bottom: 1.75rem; }\n  .brand svg { height: 19px; width: auto; }\n  .status { display: flex; justify-content: center; margin-bottom: 1.125rem; }\n  .icon { display: none; line-height: 0; }\n  .icon svg { display: block; }\n  .card[data-status=\"pending\"] .icon-pending,\n  .card[data-status=\"success\"] .icon-success,\n  .card[data-status=\"error\"] .icon-error,\n  .card[data-status=\"cancelled\"] .icon-cancelled { display: block; }\n  .icon-success { color: var(--oc-success); }\n  .icon-error { color: var(--oc-error); }\n  .icon-pending { color: var(--oc-text-weak); }\n  .icon-cancelled { color: var(--oc-icon-base); }\n  .headline { margin: 0; font-size: 1.1875rem; font-weight: 500; line-height: 1.3; letter-spacing: -0.012em; color: var(--oc-text-strong); }\n  .message { margin: 0.5rem 0 0; font-size: 0.9375rem; color: var(--oc-text-base); }\n  .detail {\n    margin: 1.25rem 0 0;\n    padding: 0.75rem 0.875rem;\n    text-align: left;\n    font-family: var(--oc-font-mono);\n    font-size: 0.8125rem;\n    line-height: 1.55;\n    color: var(--oc-text-strong);\n    background: var(--oc-detail-bg);\n    border: 1px solid var(--oc-detail-border);\n    border-radius: 8px;\n    white-space: pre-wrap;\n    word-break: break-word;\n    max-height: 9.5rem;\n    overflow: auto;\n  }\n  .detail[hidden] { display: none; }\n  .footnote { margin: 1.5rem 0 0; font-size: 0.8125rem; color: var(--oc-text-weak); }\n  .spinner { animation: oc-spin 0.8s linear infinite; transform-origin: center; }\n  @keyframes oc-spin { to { transform: rotate(360deg); } }\n"

let wordmark = "<svg class=\"wordmark\" xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 234 42\" fill=\"none\" aria-label=\"OpenCode\" role=\"img\">\n        <path d=\"M18 30H6V18H18V30Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M18 12H6V30H18V12ZM24 36H0V6H24V36Z\" fill=\"var(--oc-icon-base)\" />\n        <path d=\"M48 30H36V18H48V30Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M36 30H48V12H36V30ZM54 36H36V42H30V6H54V36Z\" fill=\"var(--oc-icon-base)\" />\n        <path d=\"M84 24V30H66V24H84Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M84 24H66V30H84V36H60V6H84V24ZM66 18H78V12H66V18Z\" fill=\"var(--oc-icon-base)\" />\n        <path d=\"M108 36H96V18H108V36Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M108 12H96V36H90V6H108V12ZM114 36H108V12H114V36Z\" fill=\"var(--oc-icon-base)\" />\n        <path d=\"M144 30H126V18H144V30Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M144 12H126V30H144V36H120V6H144V12Z\" fill=\"var(--oc-icon-strong)\" />\n        <path d=\"M168 30H156V18H168V30Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M168 12H156V30H168V12ZM174 36H150V6H174V36Z\" fill=\"var(--oc-icon-strong)\" />\n        <path d=\"M198 30H186V18H198V30Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M198 12H186V30H198V12ZM204 36H180V6H198V0H204V36Z\" fill=\"var(--oc-icon-strong)\" />\n        <path d=\"M234 24V30H216V24H234Z\" fill=\"var(--oc-icon-weak)\" />\n        <path d=\"M216 12V18H228V12H216ZM234 24H216V30H234V36H210V6H234V24Z\" fill=\"var(--oc-icon-strong)\" />\n      </svg>"

let icon_check = "<svg viewBox=\"0 0 24 24\" width=\"30\" height=\"30\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><circle cx=\"12\" cy=\"12\" r=\"9\" /><path d=\"m8.5 12.5 2.4 2.4 4.6-5.4\" /></svg>"

let icon_cross = "<svg viewBox=\"0 0 24 24\" width=\"30\" height=\"30\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><circle cx=\"12\" cy=\"12\" r=\"9\" /><path d=\"m9 9 6 6m0-6-6 6\" /></svg>"

let icon_dash = "<svg viewBox=\"0 0 24 24\" width=\"30\" height=\"30\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" stroke-linecap=\"round\"><circle cx=\"12\" cy=\"12\" r=\"9\" /><path d=\"M8.5 12h7\" /></svg>"

let icon_spinner = "<svg class=\"spinner\" viewBox=\"0 0 24 24\" width=\"30\" height=\"30\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"2\" stroke-linecap=\"round\"><circle cx=\"12\" cy=\"12\" r=\"9\" opacity=\"0.2\" /><path d=\"M21 12a9 9 0 0 0-9-9\" /></svg>"

let render_card ~status ~headline ~message ?detail ~footnote () =
  let detail =
    match detail with
    | Some detail ->
        let trimmed =
          let len = String.length detail in
          let start = ref 0 and stop = ref len in
          while
            !start < len
            && (detail.[!start] = ' ' || detail.[!start] = '\t'
               || detail.[!start] = '\n' || detail.[!start] = '\r')
          do
            incr start
          done;
          while
            !stop > !start
            && (detail.[!stop - 1] = ' ' || detail.[!stop - 1] = '\t'
               || detail.[!stop - 1] = '\n' || detail.[!stop - 1] = '\r')
          do
            decr stop
          done;
          String.sub detail !start (!stop - !start)
        in
        if trimmed = "" then None else Some trimmed
    | None -> None
  in
  Printf.sprintf
    {|<main class="card" id="oc-card" data-status="%s" role="status" aria-live="polite">
      <div class="brand">%s</div>
      <div class="status" aria-hidden="true">
        <span class="icon icon-pending">%s</span>
        <span class="icon icon-success">%s</span>
        <span class="icon icon-error">%s</span>
        <span class="icon icon-cancelled">%s</span>
      </div>
      <h1 class="headline" id="oc-headline">%s</h1>
      <p class="message" id="oc-message">%s</p>
      <pre class="detail" id="oc-detail"%s>%s</pre>
      <p class="footnote" id="oc-footnote">%s</p>
    </main>|}
    status wordmark icon_spinner icon_check icon_cross icon_dash
    (escape_html headline) message
    (match detail with Some _ -> "" | None -> " hidden")
    (match detail with Some detail -> escape_html detail | None -> "")
    (escape_html footnote)

let render_document ~title ~body ?script () =
  Printf.sprintf
    {|<!doctype html>
<html lang="en">
  <head>
    <meta charset="utf-8" />
    <meta name="viewport" content="width=device-width, initial-scale=1" />
    <meta name="robots" content="noindex" />
    <title>%s \xc2\xb7 OpenCode</title>
    <style>%s</style>
  </head>
  <body>
    %s%s
  </body>
</html>|}
    (escape_html title) styles body
    (match script with
     | Some script -> "\n    <script>" ^ script ^ "</script>"
     | None -> "")

let auto_close_script = "setTimeout(function(){try{window.close()}catch(e){}},2500)"

let success ?provider ?(auto_close = true) () =
  render_document ~title:"Authorization successful"
    ~body:
      (render_card ~status:"success" ~headline:"Authorization successful"
         ~message:
           (match provider with
            | Some provider ->
                "OpenCode is now connected to " ^ escape_html provider ^ "."
            | None -> "OpenCode is now authorized.")
         ~footnote:"You can close this window." ())
    ?script:(if auto_close then Some auto_close_script else None)
    ()

let error ?provider detail =
  render_document ~title:"Authorization failed"
    ~body:
      (render_card ~status:"error" ~headline:"Authorization failed"
         ~message:
           (match provider with
            | Some provider ->
                "OpenCode couldn't finish connecting to "
                ^ escape_html provider ^ "."
            | None -> "OpenCode couldn't complete authorization.")
         ~detail ~footnote:"Close this window and try again from OpenCode."
         ())
    ()

let cancelled ?provider () =
  render_document ~title:"Authorization cancelled"
    ~body:
      (render_card ~status:"cancelled" ~headline:"Authorization cancelled"
         ~message:
           (match provider with
            | Some provider ->
                "You didn't connect OpenCode to " ^ escape_html provider ^ "."
            | None -> "OpenCode wasn't connected.")
         ~footnote:"You can close this window." ())
    ()

let script_string value =
  let json = Json.to_string (Json.String value) in
  let buf = Buffer.create (String.length json) in
  String.iter
    (fun c ->
      if c = '<' then Buffer.add_string buf "\\u003c"
      else Buffer.add_char buf c)
    json;
  Buffer.contents buf

let bootstrap_script ~token_path ~provider =
  Printf.sprintf
    {|var PROVIDER=%s;
var TOKEN_URL=new URL(%s,window.location.origin).href;
(function(){
  var card=document.getElementById("oc-card"),headline=document.getElementById("oc-headline"),message=document.getElementById("oc-message"),detail=document.getElementById("oc-detail"),footnote=document.getElementById("oc-footnote");
  function fail(text){card.dataset.status="error";headline.textContent="Authorization failed";message.textContent=PROVIDER?("OpenCode couldn't finish connecting to "+PROVIDER+"."):"OpenCode couldn't complete authorization.";if(text){detail.textContent=text;detail.hidden=false}footnote.textContent="Close this window and try again from OpenCode."}
  function ok(){card.dataset.status="success";headline.textContent="Authorization successful";message.textContent=PROVIDER?("OpenCode is now connected to "+PROVIDER+"."):"OpenCode is now authorized.";detail.hidden=true;footnote.textContent="You can close this window.";setTimeout(function(){try{window.close()}catch(e){}},2500)}
  try{
    var hash=new URLSearchParams((window.location.hash||"").slice(1));
    var search=new URLSearchParams(window.location.search||"");
    var err=hash.get("error")||search.get("error");
    var errDescription=hash.get("error_description")||search.get("error_description");
    var body=err?{error:err,error_description:errDescription||""}:{access_token:hash.get("access_token")||"",expires_in:hash.get("expires_in")||"0",state:hash.get("state")||""};
    fetch(TOKEN_URL,{method:"POST",headers:{"Content-Type":"application/json"},body:JSON.stringify(body)}).then(function(res){
      if(!res.ok)return res.text().catch(function(){return""}).then(function(t){throw new Error(t||("callback failed ("+res.status+")"))});
      if(err){fail(errDescription||err);return}
      ok();
    }).catch(function(e){fail(String(e&&e.message?e.message:e))});
  }catch(e){fail(String(e&&e.message?e.message:e))}
})()|}
    (script_string (Option.value provider ~default:""))
    (script_string token_path)

(* For flows where the credential arrives in the URL fragment
   (implicit grant), the browser must relay it back to the loopback
   server. This renders a pending page whose script reads the
   fragment, POSTs it to [token_path], then resolves to the success
   or error state in place. *)
let bootstrap ~token_path ?provider () =
  render_document ~title:"Finishing sign-in"
    ~body:
      (render_card ~status:"pending" ~headline:"Finishing sign-in"
         ~message:
           (match provider with
            | Some provider ->
                "Completing your " ^ escape_html provider ^ " authorization."
            | None -> "Completing authorization.")
         ~footnote:"You can close this window once sign-in finishes." ())
    ~script:(bootstrap_script ~token_path ~provider)
    ()
