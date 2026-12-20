(* Mirror stub for lib/tool_web.ml: Webfetch scripted
   leaf (assert_not_denied first, then authorize; url
   "FAIL" fails) and Websearch constants. The fetch
   permission request carries url metadata plus a
   metadata_json with the timeout number. *)

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
  metadata : (string * string) list;
  metadata_json : Json.t option;
}

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m = 0 || go 0

module Webfetch = struct
  let name = "webfetch"
  let id = "opencode.tool.webfetch"
  let description = "Fetch a URL (stub)."

  type format = Text | Markdown | Html

  let format_to_string = function
    | Text -> "text"
    | Markdown -> "markdown"
    | Html -> "html"

  let format_of_string = function
    | "text" -> Some Text
    | "markdown" -> Some Markdown
    | "html" -> Some Html
    | _ -> None

  type input = { url : string; format : format; timeout : float option }

  type output = { content_type : string; output : string }

  type result = {
    output : output;
    content : string;
    metadata_content_type : string;
  }

  let permission_request (input : input) =
    {
      action = name;
      resources = [ input.url ];
      save = [ "*" ];
      metadata = [ ("url", input.url) ];
      metadata_json =
        Some
          (Json.Object
             ([ ("url", Json.String input.url) ]
             @
             match input.timeout with
             | Some timeout ->
                 [ ("timeout", Json.Number (Printf.sprintf "%g" timeout)) ]
             | None -> []));
    }

  let execute ~authorize ~assert_not_denied (input : input) =
    if contains input.url "SLOW" then Thread.delay 0.03;
    match assert_not_denied (permission_request input) with
    | Error message -> Error message
    | Ok () -> (
        match authorize (permission_request input) with
        | Error message -> Error message
        | Ok () ->
            if contains input.url "FAIL" then Error "fetch boom"
            else
              let content_type =
                match input.format with
                | Html -> "text/html"
                | Text -> "text/plain"
                | Markdown -> "text/markdown"
              in
              let body =
                "FETCHED " ^ input.url ^ " fmt=" ^ format_to_string input.format
                ^ " timeout="
                ^ (match input.timeout with
                   | None -> "-"
                   | Some value -> Printf.sprintf "%g" value)
              in
              Ok
                {
                  output = { content_type; output = body };
                  content = body;
                  metadata_content_type = content_type;
                })
end

module Websearch = struct
  let name = "websearch"
  let id = "opencode.tool.websearch"
  let description ?year:_ () = "Search the web (stub)."
end
