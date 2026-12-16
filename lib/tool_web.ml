(* The [webfetch] and [websearch] tools, mirroring opencode's built-ins.
   Source evidence: packages/core/src/tool/plugin/{webfetch,websearch}.ts,
   packages/core/src/tool/{html-markdown,http-body}.ts,
   packages/core/src/{mime,websearch}.ts and
   packages/schema/src/websearch.ts in the original tree.

   Webfetch delegates HTTP to the system [curl] binary with redirects
   disabled, so every redirect target is permission-checked before it is
   requested, exactly as the original follows redirects manually.
   Websearch delegates the provider query to an injected callback: the
   provider registry, selection persistence and consent form live in the
   host, as in the original service split. *)

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
  metadata : (string * string) list;
}

(* ---------- small string helpers ---------- *)

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with s suffix =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let contains_sub s needle =
  let n = String.length needle and len = String.length s in
  let rec go i =
    if i + n > len then false
    else if String.sub s i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let find_sub_from s needle start =
  let n = String.length needle and len = String.length s in
  let rec go i =
    if i + n > len then None
    else if String.sub s i n = needle then Some i
    else go (i + 1)
  in
  go (max 0 start)

let trim = String.trim

let split_once s sep =
  match find_sub_from s sep 0 with
  | None -> None
  | Some i ->
      Some
        ( String.sub s 0 i,
          String.sub s (i + String.length sep)
            (String.length s - i - String.length sep) )

(* ---------- HTML entities / text ---------- *)

let utf8_of_codepoint cp =
  let buf = Buffer.create 4 in
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else begin
    Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end;
  Buffer.contents buf

let named_entity = function
  | "amp" -> Some "&"
  | "lt" -> Some "<"
  | "gt" -> Some ">"
  | "quot" -> Some "\""
  | "apos" -> Some "'"
  | "nbsp" -> Some "\xc2\xa0"
  | "copy" -> Some "\xc2\xa9"
  | "reg" -> Some "\xc2\xae"
  | "trade" -> Some "\xe2\x84\xa2"
  | "hellip" -> Some "\xe2\x80\xa6"
  | "mdash" -> Some "\xe2\x80\x94"
  | "ndash" -> Some "\xe2\x80\x93"
  | "lsquo" -> Some "\xe2\x80\x98"
  | "rsquo" -> Some "\xe2\x80\x99"
  | "ldquo" -> Some "\xe2\x80\x9c"
  | "rdquo" -> Some "\xe2\x80\x9d"
  | "laquo" -> Some "\xc2\xab"
  | "raquo" -> Some "\xc2\xbb"
  | "eacute" -> Some "\xc3\xa9"
  | "egrave" -> Some "\xc3\xa8"
  | "agrave" -> Some "\xc3\xa0"
  | "ccedil" -> Some "\xc3\xa7"
  | "uuml" -> Some "\xc3\xbc"
  | "ouml" -> Some "\xc3\xb6"
  | "auml" -> Some "\xc3\xa4"
  | "szlig" -> Some "\xc3\x9f"
  | _ -> None

let decode_entities s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec go i =
    if i >= len then ()
    else if s.[i] = '&' then
      match find_sub_from s ";" i with
      | Some j when j - i <= 12 && j > i + 1 ->
          let body = String.sub s (i + 1) (j - i - 1) in
          let decoded =
            if starts_with body "#x" || starts_with body "#X" then
              int_of_string_opt ("0" ^ String.sub body 1 (String.length body - 1))
              |> Option.map utf8_of_codepoint
            else if starts_with body "#" then
              int_of_string_opt (String.sub body 1 (String.length body - 1))
              |> Option.map utf8_of_codepoint
            else named_entity body
          in
          (match decoded with
           | Some text ->
               Buffer.add_string buf text;
               go (j + 1)
           | None ->
               Buffer.add_char buf s.[i];
               go (i + 1))
      | _ ->
          Buffer.add_char buf s.[i];
          go (i + 1)
    else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

(* ---------- tiny HTML tokenizer ---------- *)

type html_event =
  | Open_tag of string * (string * string) list * bool (* self-closing *)
  | Close_tag of string
  | Html_text of string

let parse_attrs s =
  let len = String.length s in
  let rec skip_ws i =
    if i < len && (s.[i] = ' ' || s.[i] = '\t' || s.[i] = '\n' || s.[i] = '\r')
    then skip_ws (i + 1)
    else i
  in
  let rec go i acc =
    let i = skip_ws i in
    if i >= len || s.[i] = '/' then List.rev acc
    else
      let start = i in
      let rec name_end j =
        if j < len && s.[j] <> '=' && s.[j] <> ' ' && s.[j] <> '\t'
           && s.[j] <> '\n' && s.[j] <> '/' && s.[j] <> '>'
        then name_end (j + 1)
        else j
      in
      let j = name_end i in
      if j = start then go (i + 1) acc
      else
        let name = String.lowercase_ascii (String.sub s start (j - start)) in
        let j = skip_ws j in
        if j < len && s.[j] = '=' then
          let j = skip_ws (j + 1) in
          if j < len && (s.[j] = '"' || s.[j] = '\'') then
            let quote = s.[j] in
            let rec value_end k =
              if k < len && s.[k] <> quote then value_end (k + 1) else k
            in
            let k = value_end (j + 1) in
            let value = decode_entities (String.sub s (j + 1) (k - j - 1)) in
            go (min len (k + 1)) ((name, value) :: acc)
          else
            let rec value_end k =
              if k < len && s.[k] <> ' ' && s.[k] <> '\t' && s.[k] <> '\n'
                 && s.[k] <> '>'
              then value_end (k + 1)
              else k
            in
            let k = value_end j in
            go k ((name, decode_entities (String.sub s j (k - j))) :: acc)
        else go j ((name, "") :: acc)
  in
  go 0 []

let html_events html =
  let len = String.length html in
  let events = ref [] in
  let push event = events := event :: !events in
  let rec go i =
    if i >= len then ()
    else if html.[i] = '<' then
      if starts_with (String.sub html i (min 4 (len - i))) "<!--" then
        match find_sub_from html "-->" (i + 4) with
        | Some j -> go (j + 3)
        | None -> ()
      else
        match String.index_from_opt html i '>' with
        | None ->
            push (Html_text (decode_entities (String.sub html i (len - i))))
        | Some j ->
            let inside = String.sub html (i + 1) (j - i - 1) in
            let inside_trim = trim inside in
            if inside_trim = "" || inside_trim.[0] = '!' || inside_trim.[0] = '?'
            then go (j + 1)
            else if inside_trim.[0] = '/' then begin
              let name =
                String.sub inside_trim 1 (String.length inside_trim - 1)
                |> trim
                |> String.split_on_char ' '
                |> List.hd
                |> String.lowercase_ascii
              in
              push (Close_tag name);
              go (j + 1)
            end
            else begin
              let self_closing = ends_with inside_trim "/" in
              let body =
                if self_closing then
                  String.sub inside_trim 0 (String.length inside_trim - 1)
                else inside_trim
              in
              let name, rest =
                match
                  List.find_map
                    (fun sep -> split_once body sep)
                    [ " "; "\t"; "\n"; "\r" ]
                with
                | Some (name, rest) -> (name, rest)
                | None -> (body, "")
              in
              push
                (Open_tag
                   (String.lowercase_ascii name, parse_attrs rest, self_closing));
              go (j + 1)
            end
    else
      let j =
        match String.index_from_opt html i '<' with
        | Some j -> j
        | None -> len
      in
      push (Html_text (decode_entities (String.sub html i (j - i))));
      go j
  in
  go 0;
  List.rev !events

let attr name attrs = List.assoc_opt name attrs

let slice_bytes value maximum =
  if String.length value <= maximum then value
  else
    let rec back i =
      if i <= 0 then 0
      else
        let c = Char.code value.[i] in
        if c < 0x80 || c >= 0xc0 then i else back (i - 1)
    in
    String.sub value 0 (back maximum)

(* ---------- webfetch ---------- *)

module Webfetch = struct
  let name = "webfetch"
  let id = "opencode.tool.webfetch"
  let codemode = false
  let max_response_bytes = 5 * 1024 * 1024
  let default_timeout_seconds = 30.
  let max_timeout_seconds = 120.
  let max_redirects = 10

  let description =
    "Fetch content from an HTTP or HTTPS URL and return it as text, \
     markdown, or HTML. Markdown is the default.\n\n\
     Use a more targeted tool when one is available. This tool is \
     read-only. Large text results may be replaced with a preview while \
     the complete output is retained in managed storage."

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

  let default_input url = { url; format = Markdown; timeout = None }

  type output = { content_type : string; output : string }

  type result = {
    output : output;
    content : string;
    metadata_content_type : string;
  }

  let failure_message (input : input) = "Unable to fetch " ^ input.url

  let url_parameter = "The HTTP or HTTPS URL to fetch content from"

  let format_parameter =
    "The format to return the content in. Defaults to markdown."

  let timeout_parameter =
    Printf.sprintf "Optional timeout in seconds (maximum: %d)"
      (int_of_float max_timeout_seconds)

  let accept_header = function
    | Markdown ->
        "text/markdown;q=1.0, text/x-markdown;q=0.9, text/plain;q=0.8, \
         text/html;q=0.7, */*;q=0.1"
    | Text -> "text/plain;q=1.0, text/markdown;q=0.9, text/html;q=0.8, */*;q=0.1"
    | Html ->
        "text/html;q=1.0, application/xhtml+xml;q=0.9, text/plain;q=0.8, \
         text/markdown;q=0.7, */*;q=0.1"

  let user_agent =
    "Mozilla/5.0 AppleWebKit/537.36 (KHTML, like Gecko); compatible; \
     OpenCode-User/1.0; +https://opencode.ai"

  let headers format agent =
    [
      ("User-Agent", agent);
      ("Accept", accept_header format);
      ("Accept-Language", "en-US,en;q=0.9");
    ]

  (* Rules match the URL as written, without the fragment. *)
  let strip_fragment url =
    match String.index_opt url '#' with
    | Some i -> String.sub url 0 i
    | None -> url

  let scheme_of url =
    match split_once url "://" with
    | Some (scheme, _) -> Some (String.lowercase_ascii scheme)
    | None -> None

  let authority_of url =
    match split_once url "://" with
    | None -> None
    | Some (_, rest) ->
        let stop =
          List.fold_left
            (fun acc sep ->
              match String.index_opt rest sep with
              | Some i -> min acc i
              | None -> acc)
            (String.length rest) [ '/'; '?'; '#' ]
        in
        Some (String.sub rest 0 stop)

  let validate_url url =
    if String.contains url ' ' || String.contains url '\t'
       || String.contains url '\n' || String.contains url '\r'
    then Error "Invalid URL"
    else
      match scheme_of url with
      | Some ("http" | "https") -> (
          match authority_of url with
          | Some authority when authority <> "" ->
              if String.contains authority '@' then
                Error "URL must not include credentials"
              else Ok ()
          | _ -> Error "Invalid URL")
      | Some _ -> Error "URL must use http:// or https://"
      | None -> Error "Invalid URL"

  let permission_request (input : input) =
    let url = strip_fragment input.url in
    let metadata =
      [ ("url", input.url); ("format", format_to_string input.format) ]
      @ (match input.timeout with
         | Some timeout ->
             [
               ( "timeout",
                 if Float.is_integer timeout then
                   string_of_int (int_of_float timeout)
                 else string_of_float timeout );
             ]
         | None -> [])
    in
    { action = name; resources = [ url ]; save = Permission.site url; metadata }

  let redirect_request (input : input) next =
    {
      action = name;
      resources = [ next ];
      save = [];
      metadata =
        [ ("url", next); ("format", format_to_string input.format) ];
    }

  (* Resolve a Location header against the current URL (RFC 3986 subset:
     absolute, scheme-relative, absolute-path, query-only, relative). *)
  let resolve_redirect ~current location =
    let location = strip_fragment (trim location) in
    if contains_sub location "://" then location
    else
      let scheme = Option.value (scheme_of current) ~default:"https" in
      let authority = Option.value (authority_of current) ~default:"" in
      let origin = scheme ^ "://" ^ authority in
      if starts_with location "//" then scheme ^ ":" ^ location
      else if starts_with location "/" then origin ^ location
      else if starts_with location "?" then
        let base =
          match String.index_opt current '?' with
          | Some i -> String.sub current 0 i
          | None -> current
        in
        base ^ location
      else
        let path =
          match split_once current "://" with
          | Some (_, rest) -> (
              match String.index_opt rest '/' with
              | Some i -> String.sub rest i (String.length rest - i)
              | None -> "/")
          | None -> "/"
        in
        let path =
          match String.index_opt path '?' with
          | Some i -> String.sub path 0 i
          | None -> path
        in
        let directory =
          match String.rindex_opt path '/' with
          | Some i -> String.sub path 0 (i + 1)
          | None -> "/"
        in
        (* Collapse "." and ".." segments lexically. *)
        let parts = String.split_on_char '/' (directory ^ location) in
        let rec normalize acc = function
          | [] -> List.rev acc
          | ("" | ".") :: rest -> normalize acc rest
          | ".." :: rest -> (
              match acc with
              | _ :: tail -> normalize tail rest
              | [] -> normalize [] rest)
          | part :: rest -> normalize (part :: acc) rest
        in
        origin ^ "/" ^ String.concat "/" (normalize [] parts)

  (* ---------- HTML conversion ---------- *)

  let omitted_tags =
    [ "script"; "style"; "noscript"; "iframe"; "object"; "embed" ]

  let extract_text_from_html html =
    let buf = Buffer.create (String.length html) in
    let skip = ref 0 in
    List.iter
      (function
        | Open_tag (tag, _, self_closing) ->
            if !skip > 0 || List.mem tag omitted_tags then
              if not self_closing then incr skip
        | Close_tag _ -> if !skip > 0 then decr skip
        | Html_text text -> if !skip = 0 then Buffer.add_string buf text)
      (html_events html);
    trim (Buffer.contents buf)

  let markdown_omitted = omitted_tags @ [ "meta"; "link"; "template"; "head" ]

  let block_tags =
    [
      "address"; "article"; "aside"; "details"; "dialog"; "div"; "dl";
      "fieldset"; "figcaption"; "figure"; "footer"; "form"; "header";
      "main"; "nav"; "p"; "section"; "summary"; "h1"; "h2"; "h3"; "h4";
      "h5"; "h6"; "ul"; "ol"; "table"; "blockquote"; "pre"; "hr";
    ]

  let collapse_ws text =
    let buf = Buffer.create (String.length text) in
    let pending = ref false in
    String.iter
      (fun c ->
        if c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0c' then
          pending := true
        else begin
          if !pending then Buffer.add_char buf ' ';
          pending := false;
          Buffer.add_char buf c
        end)
      text;
    if !pending && Buffer.length buf > 0 then Buffer.add_char buf ' ';
    Buffer.contents buf

  let escape_markdown text =
    let buf = Buffer.create (String.length text + 8) in
    String.iter
      (fun c ->
        if List.mem c [ '\\'; '`'; '*'; '_'; '['; ']'; '<'; '>'; '|'; '~' ]
        then Buffer.add_char buf '\\';
        Buffer.add_char buf c)
      text;
    Buffer.contents buf

  let convert_html_to_markdown html =
    let out = Buffer.create (min (String.length html) max_response_bytes) in
    let skip = ref 0 in
    let pre = ref 0 in
    let quote = ref 0 in
    let lists = ref [] in
    (* (ordered, next index) stack *)
    let link = ref None in
    (* (href, buffer) while inside <a> *)
    let row_cells = ref None in
    let cell_count = ref 0 in
    let first_row = ref true in
    let emit text =
      match !link with
      | Some (_, buf) -> Buffer.add_string buf text
      | None -> Buffer.add_string out text
    in
    let at_line_start () =
      let len = Buffer.length out in
      len = 0 || Buffer.nth out (len - 1) = '\n'
    in
    let block_break () =
      if Buffer.length out > 0 && not (ends_with (Buffer.contents out) "\n\n")
      then begin
        if not (at_line_start ()) then Buffer.add_char out '\n';
        Buffer.add_char out '\n'
      end
    in
    let quote_prefix () =
      if !quote > 0 && at_line_start () then
        for _ = 1 to min 8 !quote do
          Buffer.add_string out "> "
        done
    in
    List.iter
      (function
        | Html_text text ->
            if !skip = 0 then
              if !pre > 0 then emit text
              else
                let text = collapse_ws text in
                if trim text <> "" || text = " " then begin
                  quote_prefix ();
                  emit (escape_markdown text)
                end
        | Open_tag (tag, attrs, self_closing) ->
            if !skip > 0 || List.mem tag markdown_omitted
               || attr "hidden" attrs <> None
            then begin
              if not self_closing then incr skip
            end
            else begin
              (match tag with
               | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" ->
                   block_break ();
                   quote_prefix ();
                   let level = Char.code tag.[1] - Char.code '0' in
                   Buffer.add_string out (String.make level '#' ^ " ")
               | "p" | "div" | "section" | "article" | "main" | "header"
               | "footer" | "nav" | "aside" | "figure" | "figcaption"
               | "details" | "summary" | "form" | "fieldset" | "address"
               | "dl" | "dt" | "dd" ->
                   block_break ()
               | "br" -> emit "\n"
               | "hr" ->
                   block_break ();
                   Buffer.add_string out "---";
                   block_break ()
               | "strong" | "b" -> emit "**"
               | "em" | "i" -> emit "*"
               | "del" | "s" -> emit "~~"
               | "code" -> if !pre = 0 then emit "`"
               | "pre" ->
                   block_break ();
                   Buffer.add_string out "```\n";
                   incr pre
               | "blockquote" ->
                   block_break ();
                   incr quote;
                   quote_prefix ()
               | "ul" ->
                   block_break ();
                   lists := (false, 1) :: !lists
               | "ol" ->
                   block_break ();
                   let start =
                     attr "start" attrs
                     |> Option.map int_of_string_opt
                     |> Option.join
                     |> Option.value ~default:1
                   in
                   lists := (true, start) :: !lists
               | "li" -> (
                   if not (at_line_start ()) then Buffer.add_char out '\n';
                   let indent =
                     String.make (max 0 (List.length !lists - 1) * 2) ' '
                   in
                   match !lists with
                   | (true, next) :: rest ->
                       lists := (true, next + 1) :: rest;
                       Buffer.add_string out
                         (indent ^ string_of_int next ^ ". ")
                   | _ -> Buffer.add_string out (indent ^ "- "))
               | "a" ->
                   let href = Option.value (attr "href" attrs) ~default:"" in
                   link := Some (href, Buffer.create 64)
               | "img" ->
                   let alt = Option.value (attr "alt" attrs) ~default:"" in
                   let src = Option.value (attr "src" attrs) ~default:"" in
                   emit (Printf.sprintf "![%s](%s)" alt src)
               | "table" ->
                   block_break ();
                   first_row := true
               | "tr" ->
                   row_cells := Some [];
                   cell_count := 0;
                   if not (at_line_start ()) then Buffer.add_char out '\n';
                   Buffer.add_string out "| "
               | "td" | "th" ->
                   if !cell_count > 0 then Buffer.add_string out " | ";
                   incr cell_count
               | _ -> ());
              if self_closing && List.mem tag block_tags then block_break ()
            end
        | Close_tag tag ->
            if !skip > 0 then decr skip
            else
              match tag with
              | "strong" | "b" -> emit "**"
              | "em" | "i" -> emit "*"
              | "del" | "s" -> emit "~~"
              | "code" -> if !pre = 0 then emit "`"
              | "pre" ->
                  if !pre > 0 then decr pre;
                  if not (at_line_start ()) then Buffer.add_char out '\n';
                  Buffer.add_string out "```";
                  block_break ()
              | "blockquote" ->
                  if !quote > 0 then decr quote;
                  block_break ()
              | "ul" | "ol" -> (
                  (match !lists with _ :: rest -> lists := rest | [] -> ());
                  block_break ())
              | "li" -> Buffer.add_char out '\n'
              | "a" -> (
                  match !link with
                  | Some (href, buf) ->
                      link := None;
                      let text = trim (Buffer.contents buf) in
                      if href = "" || text = "" then emit text
                      else emit (Printf.sprintf "[%s](%s)" text href)
                  | None -> ())
              | "td" | "th" -> ()
              | "tr" -> (
                  match !row_cells with
                  | Some _ ->
                      row_cells := None;
                      Buffer.add_string out " |\n";
                      if !first_row && !cell_count > 0 then begin
                        first_row := false;
                        Buffer.add_string out "|";
                        for _ = 1 to !cell_count do
                          Buffer.add_string out " --- |"
                        done;
                        Buffer.add_char out '\n'
                      end
                  | None -> ())
              | tag when List.mem tag block_tags -> block_break ()
              | _ -> ())
      (html_events html);
    let text = Buffer.contents out in
    let rec squeeze s =
      match find_sub_from s "\n\n\n" 0 with
      | None -> s
      | Some i ->
          squeeze
            (String.sub s 0 i ^ "\n\n"
            ^ String.sub s (i + 3) (String.length s - i - 3))
    in
    slice_bytes (trim (squeeze text)) max_response_bytes

  let convert content content_type format =
    if not (contains_sub (String.lowercase_ascii content_type) "text/html")
    then content
    else
      match format with
      | Markdown -> convert_html_to_markdown content
      | Text -> extract_text_from_html content
      | Html -> content

  (* ---------- curl transport ---------- *)

  type response = {
    status : int;
    headers : (string * string) list;
    body : string;
    body_too_large : bool;
  }

  let header_value name headers =
    List.assoc_opt (String.lowercase_ascii name) headers

  type transport_error =
    | Message of string
    | Cloudflare_challenge
    | Timed_out

  let parse_response raw =
    let rec parse_block offset =
      match find_sub_from raw "\r\n\r\n" offset with
      | None -> None
      | Some header_end ->
          let header_text = String.sub raw offset (header_end - offset) in
          let lines = String.split_on_char '\n' header_text in
          (match lines with
           | [] -> None
           | status_line :: rest ->
               let status =
                 match String.split_on_char ' ' (trim status_line) with
                 | _ :: code :: _ -> int_of_string_opt code
                 | _ -> None
               in
               (match status with
                | None -> None
                | Some status ->
                    let headers =
                      List.filter_map
                        (fun line ->
                          match split_once (trim line) ":" with
                          | Some (name, value) ->
                              Some
                                ( String.lowercase_ascii (trim name),
                                  trim value )
                          | None -> None)
                        rest
                    in
                    let body_start = header_end + 4 in
                    if status = 100 then parse_block body_start
                    else
                      Some
                        {
                          status;
                          headers;
                          body =
                            String.sub raw body_start
                              (String.length raw - body_start);
                          body_too_large = false;
                        }))
    in
    parse_block 0

  (* Run curl once. Raw output is capped a little above the response
     limit so an oversized body is detected without unbounded memory;
     the caller checks the declared length and the collected body. *)
  let run_curl ~curl_path ~deadline ~url ~headers =
    let args =
      [ curl_path; "-q"; "-sS"; "-i"; "--max-redirs"; "0" ]
      @ List.concat_map (fun (name, value) -> [ "-H"; name ^ ": " ^ value ]) headers
      @ [ "--"; url ]
    in
    let out_r, out_w = Unix.pipe () in
    let err_r, err_w = Unix.pipe () in
    let devnull = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
    let pid =
      try
        Unix.create_process curl_path (Array.of_list args) devnull out_w err_w
      with Unix.Unix_error (err, _, _) ->
        Unix.close out_r;
        Unix.close out_w;
        Unix.close err_r;
        Unix.close err_w;
        Unix.close devnull;
        raise (Failure (Unix.error_message err))
    in
    Unix.close out_w;
    Unix.close err_w;
    Unix.close devnull;
    Unix.set_nonblock out_r;
    Unix.set_nonblock err_r;
    let raw = Buffer.create 65536 in
    let err_buf = Buffer.create 1024 in
    let raw_cap = max_response_bytes + (1024 * 1024) in
    let too_large = ref false in
    let timed_out = ref false in
    let open_fds = ref [ out_r; err_r ] in
    let chunk = Bytes.create 65536 in
    while !open_fds <> [] do
      let remaining = deadline -. Unix.gettimeofday () in
      if remaining <= 0. then begin
        timed_out := true;
        (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
        open_fds := []
      end
      else
        match Unix.select !open_fds [] [] (min remaining 0.25) with
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> ()
        | ready, _, _ ->
            List.iter
              (fun fd ->
                match Unix.read fd chunk 0 (Bytes.length chunk) with
                | 0 -> open_fds := List.filter (fun other -> other <> fd) !open_fds
                | n ->
                    if fd = out_r then begin
                      if Buffer.length raw + n > raw_cap then begin
                        too_large := true;
                        let keep = max 0 (raw_cap - Buffer.length raw) in
                        Buffer.add_subbytes raw chunk 0 keep;
                        (try Unix.kill pid Sys.sigkill
                         with Unix.Unix_error _ -> ());
                        open_fds := []
                      end
                      else Buffer.add_subbytes raw chunk 0 n
                    end
                    else if Buffer.length err_buf < 8192 then
                      Buffer.add_subbytes err_buf chunk 0
                        (min n (8192 - Buffer.length err_buf))
                | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
                | exception Unix.Unix_error _ ->
                    open_fds := List.filter (fun other -> other <> fd) !open_fds)
              ready
    done;
    Unix.close out_r;
    Unix.close err_r;
    let _, status = Unix.waitpid [] pid in
    if !timed_out then Error Timed_out
    else
      match parse_response (Buffer.contents raw) with
      | Some response ->
          Ok { response with body_too_large = !too_large }
      | None ->
          let detail = trim (Buffer.contents err_buf) in
          let code =
            match status with
            | Unix.WEXITED code -> code
            | Unix.WSIGNALED signal -> 128 + signal
            | Unix.WSTOPPED signal -> 128 + signal
          in
          Error
            (Message
               (if detail <> "" then detail
                else Printf.sprintf "curl exited with code %d" code))

  let redirect_statuses = [ 301; 302; 303; 307; 308 ]

  let rec fetch_chain ~curl_path ~deadline ~assert_not_denied ~input ~agent
      ~redirects url =
    match
      run_curl ~curl_path ~deadline ~url ~headers:(headers input.format agent)
    with
    | Error _ as error -> error
    | Ok response -> (
        match header_value "location" response.headers with
        | Some location when List.mem response.status redirect_statuses ->
            if redirects >= max_redirects then
              Error
                (Message
                   (Printf.sprintf "Too many redirects (more than %d)"
                      max_redirects))
            else
              let next = resolve_redirect ~current:url location in
              (match validate_url next with
               | Error message -> Error (Message message)
               | Ok () -> (
                   match assert_not_denied (redirect_request input next) with
                   | Error message -> Error (Message message)
                   | Ok () ->
                       fetch_chain ~curl_path ~deadline ~assert_not_denied
                         ~input ~agent ~redirects:(redirects + 1) next))
        | _ ->
            if response.status = 403
               && header_value "cf-mitigated" response.headers
                  = Some "challenge"
            then Error Cloudflare_challenge
            else if response.status < 200 || response.status >= 300 then
              Error
                (Message
                   (Printf.sprintf "StatusCode: non 2xx status code (%d GET %s)"
                      response.status url))
            else Ok response)

  let mime_essence content_type =
    let base =
      match split_once content_type ";" with
      | Some (base, _) -> base
      | None -> content_type
    in
    String.lowercase_ascii (trim base)

  let is_image_attachment mime =
    starts_with mime "image/" && mime <> "image/svg+xml"
    && mime <> "image/vnd.fastbidsheet"

  let is_textual mime =
    mime = "" || starts_with mime "text/" || mime = "application/json"
    || ends_with mime "+json" || mime = "application/xml"
    || ends_with mime "+xml" || mime = "application/javascript"
    || mime = "application/x-javascript"

  (* [authorize] is the original permission.assert for the requested URL;
     [assert_not_denied] is permission.assertNotDenied for each redirect
     target. Both return the model-facing denial message on refusal. *)
  let execute ?(curl_path = "curl") ~authorize ~assert_not_denied
      (input : input) =
    match input.timeout with
    | Some timeout
      when (not (Float.is_finite timeout)) || timeout <= 0.
           || timeout > max_timeout_seconds ->
        Error
          (Printf.sprintf
             "Invalid tool input: timeout must be greater than 0 and at \
              most %d"
             (int_of_float max_timeout_seconds))
    | _ -> (
        let url = strip_fragment input.url in
        match validate_url url with
        | Error message -> Error message
        | Ok () -> (
            match authorize (permission_request input) with
            | Error message -> Error message
            | Ok () ->
                let timeout =
                  Option.value input.timeout ~default:default_timeout_seconds
                in
                let deadline = Unix.gettimeofday () +. timeout in
                let attempt agent =
                  fetch_chain ~curl_path ~deadline ~assert_not_denied ~input
                    ~agent ~redirects:0 url
                in
                let outcome =
                  match attempt user_agent with
                  | Error Cloudflare_challenge -> attempt "opencode"
                  | other -> other
                in
                (match outcome with
                 | Error Timed_out -> Error "Request timed out"
                 | Error Cloudflare_challenge ->
                     Error
                       (Printf.sprintf
                          "StatusCode: non 2xx status code (403 GET %s)" url)
                 | Error (Message message) -> Error message
                 | Ok response ->
                     let content_type =
                       Option.value
                         (header_value "content-type" response.headers)
                         ~default:""
                     in
                     let mime = mime_essence content_type in
                     if is_image_attachment mime then
                       Error
                         ("Unsupported fetched image content type: " ^ mime)
                     else if not (is_textual mime) then
                       Error
                         ("Unsupported fetched file content type: " ^ mime)
                     else
                       let declared =
                         header_value "content-length" response.headers
                         |> Option.map int_of_string_opt
                         |> Option.join
                       in
                       if
                         response.body_too_large
                         || String.length response.body > max_response_bytes
                         || (match declared with
                             | Some size -> size > max_response_bytes
                             | None -> false)
                       then
                         Error
                           (Printf.sprintf
                              "Response too large (exceeds %d byte limit)"
                              max_response_bytes)
                       else
                         let output =
                           convert response.body content_type input.format
                         in
                         Ok
                           {
                             output = { content_type; output };
                             content = output;
                             metadata_content_type = content_type;
                           })))
end

(* ---------- websearch ---------- *)

module Websearch = struct
  let name = "websearch"
  let id = "opencode.tool.websearch"
  let no_results = "No search results found. Please try a different query."

  let description ?year () =
    let year =
      match year with
      | Some year -> year
      | None -> (Unix.localtime (Unix.time ())).Unix.tm_year + 1900
    in
    Printf.sprintf
      "Search the web using the user's selected search integration. Use \
       this for current information beyond knowledge cutoff.\n\n\
       The current year is %d. Use this year when searching for recent \
       information or current events."
      year

  type input = { query : string }

  let query_parameter = "Websearch query"

  type search_result = {
    url : string;
    title : string option;
    content : string option;
    published : float option; (* epoch milliseconds *)
  }

  type response = { provider_id : string; results : search_result list }

  type result = {
    output : search_result list;
    content : string;
    metadata_provider : string;
  }

  let permission_request (input : input) =
    {
      action = name;
      resources = [ input.query ];
      save = [ "*" ];
      metadata = [ ("query", input.query) ];
    }

  type search_error =
    | Provider_required
    | Provider_not_found of string
    | Disabled
    | Request of {
        provider_id : string;
        status : int option;
        mcp_message : string option;
      }

  type selection = Random | Provider of string | Disable | Cancelled

  let hosted_payment_required =
    "OpenCode Web Search requires payment (HTTP 402). Check workspace \
     credits in Console \xe2\x86\x92 Settings \xe2\x86\x92 Billing or \
     choose another websearch.provider."

  let fallback_message (input : input) =
    "Unable to search the web for " ^ input.query

  let request_error_message (input : input) = function
    | Request { provider_id; status; mcp_message } -> (
        match mcp_message with
        | Some message -> "Web search failed: " ^ message
        | None -> (
            match status with
            | None -> fallback_message input
            | Some 402 when provider_id = "opencode" ->
                hosted_payment_required
            | Some 429 -> "Web search rate limited (HTTP 429)"
            | Some 401 -> "Web search authentication failed (HTTP 401)"
            | Some status ->
                Printf.sprintf "Web search request failed (HTTP %d)" status))
    | Provider_required | Provider_not_found _ | Disabled ->
        fallback_message input

  (* ISO-8601 UTC rendering of epoch milliseconds, as
     [new Date(ms).toISOString()] in the original. *)
  let iso_of_epoch_ms ms =
    let seconds = int_of_float (ms /. 1000.) in
    let millis = int_of_float ms - (seconds * 1000) in
    let days = seconds / 86400 and day_seconds = seconds mod 86400 in
    let days, day_seconds =
      if day_seconds < 0 then (days - 1, day_seconds + 86400)
      else (days, day_seconds)
    in
    (* Howard Hinnant's civil-from-days algorithm. *)
    let z = days + 719468 in
    let era = (if z >= 0 then z else z - 146096) / 146097 in
    let doe = z - (era * 146097) in
    let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
    let year = yoe + (era * 400) in
    let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
    let mp = ((5 * doy) + 2) / 153 in
    let day = doy - (((153 * mp) + 2) / 5) + 1 in
    let month = if mp < 10 then mp + 3 else mp - 9 in
    let year = if month <= 2 then year + 1 else year in
    Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" year month day
      (day_seconds / 3600)
      (day_seconds mod 3600 / 60)
      (day_seconds mod 60) millis

  let to_model_content results =
    if results = [] then no_results
    else
      results
      |> List.map (fun (hit : search_result) ->
             let title = Option.value hit.title ~default:hit.url in
             let published =
               match hit.published with
               | Some published ->
                   "\nPublished: " ^ iso_of_epoch_ms published
               | None -> ""
             in
             let content =
               match hit.content with
               | Some content when content <> "" -> "\n\n" ^ content
               | _ -> ""
             in
             Printf.sprintf "## [%s](%s)%s%s" title hit.url published content)
      |> String.concat "\n\n"

  (* [search] is the host WebSearch service query; [select_provider] is
     the consent form flow used when no provider is selected yet, and
     [persist_selection] records the choice. [on_provider] receives the
     progress provider id. *)
  let execute ~authorize ~search ?select_provider ?persist_selection
      ?on_provider (input : input) =
    match authorize (permission_request input) with
    | Error message -> Error message
    | Ok () ->
        let run provider_id =
          match search ?provider_id ~query:input.query () with
          | Ok (response : response) ->
              (match on_provider with
               | Some callback -> callback response.provider_id
               | None -> ());
              Ok
                {
                  output = response.results;
                  content = to_model_content response.results;
                  metadata_provider = response.provider_id;
                }
          | Error error -> Error error
        in
        (match run None with
         | Ok _ as ok -> ok
         | Error Provider_required -> (
             match select_provider with
             | None -> Error (fallback_message input)
             | Some select -> (
                 match select () with
                 | Error message -> Error message
                 | Ok Cancelled -> Error "Web search cancelled"
                 | Ok Disable ->
                     (match persist_selection with
                      | Some persist -> persist Disable
                      | None -> ());
                     Error (fallback_message input)
                 | Ok ((Random | Provider _) as selection) ->
                     (match persist_selection with
                      | Some persist -> persist selection
                      | None -> ());
                     let provider_id =
                       match selection with
                       | Provider provider_id -> Some provider_id
                       | _ -> None
                     in
                     (match run provider_id with
                      | Ok _ as ok -> ok
                      | Error error ->
                          Error (request_error_message input error))))
         | Error error -> Error (request_error_message input error))
end
