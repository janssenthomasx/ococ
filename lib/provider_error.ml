(* provider-error.ts + utils/provider-codes.ts + the AIError reason
   retryability of schema/errors.ts, ported 1:1 (read as text only).
   The pattern tables are the original's, verbatim; a small backtracking
   regex engine below evaluates them case-insensitively over bytes
   (the one non-ASCII alternative, Prompt 超长, matches as UTF-8 bytes,
   as in JS without the u flag matching code units of the same text). *)

(* --- mini regex: literals, ., classes, \d \s \w \b \W, groups,
   (?: ), (?= ) (?! ) (?<= ) (?<! ), alternation, * + ? {n} {n,}
   {n,m}, anchors ^ $. Greedy with backtracking, JS search semantics. --- *)

type re =
  | Empty
  | Char of char
  | Any
  | Class of bool * (char -> bool)
  | Seq of re list
  | Alt of re list
  | Rep of re * int * int option
  | Group of re
  | Capture of re
  | Start
  | End
  | Word_boundary
  | Lookahead of bool * re
  | Lookbehind of bool * re

let is_digit c = c >= '0' && c <= '9'
let is_word c = is_digit c || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0c' || c = '\x0b'

let lower c = Char.lowercase_ascii c

let parse_re src =
  let n = String.length src in
  let i = ref 0 in
  let peek () = if !i < n then Some src.[!i] else None in
  let bump () = incr i in
  let rec alt () =
    let first = seq () in
    match peek () with
    | Some '|' ->
        bump ();
        Alt (first :: alt_list ())
    | _ -> first
  and alt_list () =
    let item = seq () in
    match peek () with
    | Some '|' ->
        bump ();
        item :: alt_list ()
    | _ -> [ item ]
  and seq () =
    let rec go acc =
      match peek () with
      | None | Some '|' | Some ')' -> Seq (List.rev acc)
      | _ -> go (quantified () :: acc)
    in
    go []
  and quantified () =
    let atom = atom () in
    match peek () with
    | Some '*' ->
        bump ();
        maybe_lazy ();
        Rep (atom, 0, None)
    | Some '+' ->
        bump ();
        maybe_lazy ();
        Rep (atom, 1, None)
    | Some '?' ->
        bump ();
        maybe_lazy ();
        Rep (atom, 0, Some 1)
    | Some '{' -> (
        let save = !i in
        bump ();
        let num () =
          let s = ref "" in
          while match peek () with Some c -> is_digit c | None -> false do
            s := !s ^ String.make 1 src.[!i];
            bump ()
          done;
          if !s = "" then None else Some (int_of_string !s)
        in
        match num () with
        | None ->
            i := save;
            atom
        | Some lo -> (
            match peek () with
            | Some '}' ->
                bump ();
                maybe_lazy ();
                Rep (atom, lo, Some lo)
            | Some ',' -> (
                bump ();
                match peek () with
                | Some '}' ->
                    bump ();
                    maybe_lazy ();
                    Rep (atom, lo, None)
                | _ -> (
                    match num () with
                    | Some hi when peek () = Some '}' ->
                        bump ();
                        maybe_lazy ();
                        Rep (atom, lo, Some hi)
                    | _ ->
                        i := save;
                        atom))
            | _ ->
                i := save;
                atom))
    | _ -> atom
  and maybe_lazy () = if peek () = Some '?' then bump ()
  and atom () =
    match peek () with
    | None -> Empty
    | Some '(' ->
        bump ();
        if !i + 1 < n && src.[!i] = '?' then (
          bump ();
          match src.[!i] with
          | ':' ->
              bump ();
              let inner = alt () in
              expect ')';
              Group inner
          | '=' ->
              bump ();
              let inner = alt () in
              expect ')';
              Lookahead (true, inner)
          | '!' ->
              bump ();
              let inner = alt () in
              expect ')';
              Lookahead (false, inner)
          | '<' ->
              bump ();
              let positive = src.[!i] = '=' in
              bump ();
              let inner = alt () in
              expect ')';
              Lookbehind (positive, inner)
          | _ -> failwith ("unsupported group in pattern: " ^ src))
        else
          let inner = alt () in
          expect ')';
          Capture inner
    | Some '[' -> class_ ()
    | Some '.' ->
        bump ();
        Any
    | Some '^' ->
        bump ();
        Start
    | Some '$' ->
        bump ();
        End
    | Some '\\' ->
        bump ();
        escape ()
    | Some c ->
        bump ();
        Char (lower c)
  and expect c =
    if peek () = Some c then bump () else failwith ("bad pattern: " ^ src)
  and escape () =
    match peek () with
    | None -> Char '\\'
    | Some c ->
        bump ();
        (match c with
         | 'd' -> Class (false, is_digit)
         | 'D' -> Class (true, is_digit)
         | 's' -> Class (false, is_space)
         | 'S' -> Class (true, is_space)
         | 'w' -> Class (false, is_word)
         | 'W' -> Class (true, is_word)
         | 'b' -> Word_boundary
         | 'n' -> Char '\n'
         | 'r' -> Char '\r'
         | 't' -> Char '\t'
         | _ -> Char (lower c))
  and class_ () =
    bump ();
    let negated = if peek () = Some '^' then (bump (); true) else false in
    let preds = ref [] in
    let first = ref true in
    let read_char () =
      match peek () with
      | Some '\\' ->
          bump ();
          (match peek () with
           | Some ('d' | 's' | 'w' | 'D' | 'S' | 'W' as c) ->
               bump ();
               let base =
                 match Char.lowercase_ascii c with
                 | 'd' -> is_digit
                 | 's' -> is_space
                 | _ -> is_word
               in
               let p = if c >= 'A' && c <= 'Z' then fun ch -> not (base ch) else base in
               preds := p :: !preds;
               None
           | Some c ->
               bump ();
               Some
                 (match c with
                  | 'n' -> '\n'
                  | 'r' -> '\r'
                  | 't' -> '\t'
                  | 'b' -> '\x08'
                  | 'f' -> '\x0c'
                  | 'v' -> '\x0b'
                  | '0' -> '\x00'
                  | _ -> lower c)
           | None -> None)
      | Some c ->
          bump ();
          Some (lower c)
      | None -> None
    in
    while (match peek () with Some ']' -> !first | None -> false | _ -> true) do
      first := false;
      match read_char () with
      | None -> ()
      | Some lo ->
          if peek () = Some '-' && !i + 1 < n && src.[!i + 1] <> ']' then (
            bump ();
            match read_char () with
            | Some hi -> preds := (fun ch -> let c = lower ch in c >= lo && c <= hi) :: !preds
            | None -> preds := (fun ch -> lower ch = lo || ch = '-') :: !preds)
          else preds := (fun ch -> lower ch = lo) :: !preds
    done;
    expect ']';
    let ps = !preds in
    Class (negated, fun ch -> List.exists (fun p -> p ch) ps)
  in
  alt ()

(* Match [re] at exactly [pos]; call [k] with each end position until it
   returns Some. Captures record (start, end) in [caps]. *)
let rec match_at re s pos caps k =
  let n = String.length s in
  match re with
  | Empty -> k pos caps
  | Char c -> if pos < n && lower s.[pos] = c then k (pos + 1) caps else None
  | Any -> if pos < n && s.[pos] <> '\n' && s.[pos] <> '\r' then k (pos + 1) caps else None
  | Class (negated, p) ->
      if pos < n && (p s.[pos] <> negated) then k (pos + 1) caps else None
  | Seq items -> match_seq items s pos caps k
  | Alt options ->
      let rec go = function
        | [] -> None
        | option :: rest -> (
            match match_at option s pos caps k with
            | Some _ as hit -> hit
            | None -> go rest)
      in
      go options
  | Rep (inner, lo, hi) ->
      let rec rep count pos caps =
        let more =
          match hi with Some h when count >= h -> None | _ ->
            match_at inner s pos caps (fun pos' caps' ->
                if pos' = pos then None else rep (count + 1) pos' caps')
        in
        match more with
        | Some _ as hit -> hit
        | None -> if count >= lo then k pos caps else None
      in
      rep 0 pos caps
  | Group inner -> match_at inner s pos caps k
  | Capture inner ->
      match_at inner s pos caps (fun pos' caps' -> k pos' ((pos, pos') :: caps'))
  | Start -> if pos = 0 then k pos caps else None
  | End -> if pos = n || (pos = n - 1 && s.[pos] = '\n') then k pos caps else None
  | Word_boundary ->
      let before = pos > 0 && is_word s.[pos - 1] in
      let after = pos < n && is_word s.[pos] in
      if before <> after then k pos caps else None
  | Lookahead (positive, inner) ->
      let hit = match_at inner s pos caps (fun _ caps' -> Some caps') in
      if (hit <> None) = positive then k pos caps else None
  | Lookbehind (positive, inner) ->
      let rec try_from start =
        if start > pos then false
        else
          match match_at inner s start caps (fun pos' caps' -> if pos' = pos then Some caps' else None) with
          | Some _ -> true
          | None -> try_from (start + 1)
      in
      if try_from 0 = positive then k pos caps else None

and match_seq items s pos caps k =
  match items with
  | [] -> k pos caps
  | item :: rest -> match_at item s pos caps (fun pos' caps' -> match_seq rest s pos' caps' k)

let re_test pattern s =
  let re = parse_re pattern in
  let n = String.length s in
  let rec go pos =
    if pos > n then false
    else
      match match_at re s pos [] (fun _ caps -> Some caps) with
      | Some _ -> true
      | None -> go (pos + 1)
  in
  go 0

(* First match's capture groups (JS RegExp.exec slice(1) equivalent). *)
let re_exec_captures pattern s =
  let re = parse_re pattern in
  let n = String.length s in
  let rec go pos =
    if pos > n then None
    else
      match match_at re s pos [] (fun _ caps -> Some caps) with
      | Some caps ->
          Some
            (List.rev_map
               (fun (a, b) -> String.sub s a (b - a))
               caps)
      | None -> go (pos + 1)
  in
  go 0

(* --- provider-codes.ts --- *)

let aws_error_type = function
  | Some value ->
      let no_suffix =
        match String.index_opt value ':' with
        | Some idx -> String.sub value 0 idx
        | None -> value
      in
      let name =
        match String.index_opt no_suffix '#' with
        | Some idx -> String.sub no_suffix (idx + 1) (String.length no_suffix - idx - 1)
        | None -> no_suffix
      in
      [ name ]
  | None -> []

let json_of_string s = try Some (Json.parse_exn s) with _ -> None

let record_field json key =
  match json with Json.Object _ -> Json.find key json | _ -> None

let string_field json key =
  match record_field json key with Some (Json.String s) -> Some s | _ -> None

(* root record: the value itself, or a one-element [{error: {...}}] wrap *)
let error_root = function
  | Json.Object _ as root -> Some root
  | Json.Array [ Json.Object _ as item ] -> (
      match Json.find "error" item with
      | Some (Json.Object _) -> Some item
      | _ -> None)
  | _ -> None

let provider_codes value =
  let decoded =
    match value with
    | Some (Json.String s) -> json_of_string s
    | other -> other
  in
  match Option.bind decoded error_root with
  | None -> []
  | Some root ->
      let error = match Json.find "error" root with Some (Json.Object _ as e) -> Some e | _ -> None in
      let sub parent key =
        match parent with
        | Some p -> (match Json.find key p with Some (Json.Object _ as v) -> Some v | _ -> None)
        | None -> None
      in
      let inner = sub error "innererror" in
      let metadata = sub error "metadata" in
      let response = sub (Some root) "response" in
      let response_error = sub response "error" in
      let exception_ = sub (Some root) "exception" in
      let field parent key = Option.bind parent (fun p -> string_field p key) in
      let details =
        match Option.bind error (fun e -> Json.find "details" e) with
        | Some (Json.Array items) ->
            List.filter_map (fun item -> string_field item "reason") items
        | _ -> []
      in
      List.filter_map
        (fun x -> x)
        [
          string_field root "code";
        ]
      @ aws_error_type (string_field root "__type")
      @ aws_error_type (string_field root "code")
      @ List.filter_map
          (fun x -> x)
          [
            string_field root "error_type";
            field error "code";
            field error "type";
            field error "status";
            field error "error_type";
          ]
      @ details
      @ List.filter_map
          (fun x -> x)
          [
            field inner "code";
            field metadata "error_type";
            field response_error "code";
            field response "error_type";
            field exception_ "type";
          ]

type http_context = { url : string; status : int; headers : (string * string) list }

let reported_code body http =
  let from_body =
    match body with None -> [] | Some b -> provider_codes (Some (Json.String b))
  in
  let from_header =
    match http with
    | Some h -> aws_error_type (List.assoc_opt "x-amzn-errortype" h.headers)
    | None -> []
  in
  match from_body @ from_header with code :: _ -> Some code | [] -> None

(* --- provider-error.ts pattern tables (verbatim) --- *)

let overflow_patterns =
  [
    {|prompt is too long|};
    {|input is too long for (?:the )?(?:requested|selected) model|};
    {|too large for the model'?s configured input limit|};
    {|input tokens exceeds? the model'?s? context limit|};
    {|exceeded this model context window limit|};
    {|exceeds the context window|};
    {|exceeds (?:the )?(?:model'?s )?maximum context length(?: of [\d,]+ tokens?|\s*\([\d,]+\))|};
    {|input token count.*exceeds the maximum|};
    {|number of input tokens exceeds maximum length|};
    {|tokens in request more than max tokens allowed|};
    {|maximum prompt length is \d+|};
    {|reduce the length of the messages|};
    {|requested input length \d+ exceeds maximum input length|};
    {|maximum context length is \d+ tokens|};
    {|exceeds (?:the )?maximum allowed input length of [\d,]+ tokens?|};
    {|input(?: \(\d+ tokens\))? is longer than the model'?s context length|};
    {|exceeds the limit of \d+|};
    {|exceeds the available context size|};
    {|greater than the context length|};
    {|`inputs` tokens \+ `max_new_tokens` must be <= \d+|};
    {|context window exceeds limit|};
    {|context window exceeded|};
    {|exceeded model token limit|};
    {|context[_ ]length[_ ]exceeded|};
    {|context length is only \d+ tokens|};
    {|input length.*exceeds.*context length|};
    "prompt (?:too long|exceeds max length|\xe8\xb6\x85\xe9\x95\xbf)";
    {|too large for model with \d+ maximum context length|};
    {|prompt has [\d,]+ tokens?, but the configured context size is [\d,]+ tokens?|};
    {|model_context_window_exceeded|};
    {|range of input length should be|};
    {|too many tokens|};
    {|token limit exceeded|};
  ]

let payload_patterns =
  [
    {|request entity too large|};
    {|payload too large|};
    {|request too large|};
    {|\bdecoded body exceeds \d+ bytes\b|};
    {|\brequest bodies must be at most \d+(?:\.\d+)?\s*(?:b|bytes|kb|kib|mb|mib|gb|gib)\b|};
    {|\bmessage size \(\d+ bytes\) exceeds [\d.]+\s*mb limit\b|};
    {|\brequest body(?: is)? too large\b|};
    {|\brequest size exceeds the limit of\b|};
    {|\bexceeds the body size limit\b|};
    {|\brequest exceeds the maximum (?:size|number of bytes)\b|};
    {|\buse a smaller request size\b|};
  ]

let media_limit_codes = [ "too_many_images"; "too_many_videos"; "too_many_pdfs"; "too_many_audios" ]

let media_limit_patterns =
  [
    {|\btoo many (?:images?|pdfs?|videos?|audios?|media files?)\b(?!\s*(?:pages?|tokens?|pixels?|px|bytes?))|};
    {|\btoo much media\b|};
    {|\b(?:image|pdf|video|audio) count exceeds (?:the )?(?:max(?:imum)?|limit)\b|};
    {|\brequest contains \d+ (?:images?|pdfs?|videos?|audios?),?\s*exceeding (?:the )?(?:max(?:imum)?|limit)\b|};
    {|\b(?:total )?number of (?:the )?(?:input )?(?:images?|pdfs?|videos?|audios?)\b(?!\s*(?:pages?|tokens?|pixels?|px|bytes?)).{0,20}\bexceeds?\b.{0,25}\b(?:max(?:imum)?|limit)\b|};
    {|\bexceed(?:s|ed|ing) (?:the )?max(?:imum)? (?:allowed )?(?:number|count) of (?:images?|pdfs?|videos?|audios?)\b(?!\s*(?:pages?|tokens?|pixels?|px|bytes?))|};
    {|\bat most \d+ (?:new )?(?:image|pdf|video|audio)(?:s|\(s\))?\b(?!\s*(?:pixels?|px|mb|mib|kb|kib|gb|gib|bytes?|pages?|tokens?))|};
    {|\b(?:images?|pdfs?|videos?|audios?) exceed(?:s|ed)? the api limit\b|};
    {|\ba request may include (?:one|\d+) (?:images?|pdfs?|videos?|audios?)\b|};
  ]

let overflow_exclusions =
  [
    {|^(throttling error|service unavailable):|};
    {|rate limit|};
    {|too many requests|};
    {|\brequest size exceeds the limit of\b|};
    {|\brequest bodies must be at most\b|};
    {|max[_ ]tokens must be less than|};
    {|too many tokens(?: per day)?, please wait|};
  ]

let is_context_overflow_message message =
  (not (List.exists (fun p -> re_test p message) overflow_exclusions))
  && (List.exists (fun p -> re_test p message) overflow_patterns
     || re_test {|^4(?:00|13)\s*(status code)?\s*\(no body\)|} message)

let is_payload_too_large message = List.exists (fun p -> re_test p message) payload_patterns
let is_media_limit message = List.exists (fun p -> re_test p message) media_limit_patterns

let quota_codes =
  [
    "insufficient_quota";
    "usage_not_included";
    "billing_error";
    "gousagelimiterror";
    "budgetlimiterror";
    "freeusagelimiterror";
    "freelimitgoactiveerror";
    "creditlimitexceeded";
  ]

let auth_codes = [ "authentication_error"; "permission_error"; "permission_denied"; "api_key_invalid" ]

let server_codes =
  [
    "api_error";
    "internal_error";
    "internalserverexception";
    "modelstreamerrorexception";
    "overloaded_error";
    "server_error";
    "server_is_overloaded";
    "slow_down";
    "serviceunavailableexception";
  ]

let invalid_request_codes =
  [ "model_not_found"; "invalid_prompt"; "invalid_request"; "invalid_request_error"; "validationexception" ]

let content_policy_codes =
  [
    "content_filter";
    "content_moderation";
    "responsibleaipolicyviolation";
    "content_policy_violation";
    "image_content_policy_violation";
    "cyber_policy";
    "refusal";
    "datainspectionfailed";
    "moderation_blocked";
    "imagine:content-moderated";
    "safety";
    "prohibited_content";
    "blocklist";
    "image_safety";
    "content_blocked";
    "sensitive_words_detected";
  ]

let gateway_code_label = {|^[^:\n]+: \[([A-Za-z0-9_.-]+)\]|}
let auth_text = {|incorrect api key provided|}
let rate_limit_text = {|rate increased too quickly|rate[-_\s]?limit|too[_\s]?many[_\s]?requests|}

let quota_text =
  {|insufficient[-_\s]?(?:quota|balance)|(?<!token_)quota[-_\s]?exceeded|budget exceeded|usage limit|(?<!rate[-_\s]?)limit exhausted|package has expired|plan does not yet include|}

let content_policy_text =
  {|violating our usage policy|blocked by content filtering policy|content[-_\s]?policy|rejected (?:as a result of our|by the) safety system|detected potentially unsafe or sensitive content|rejected in accordance with our terms of use|contains sensitive content|}

let thinking_signature_text = {|invalid \W?signature\W? in \W?thinking\W? block|}

let server_error_text =
  {|\b(?:try again|(?:please |you can )?retry (?:the |this |your )?request|try (?:the |this |your )?request again|(?:currently |temporarily )?at capacity|overloaded|temporarily unavailable|service[-_\s]?unavailable|(?:server|internal)[-_\s]?error|server (?:is )?busy|provider returned (?:an )?error|resource[-_\s]?exhausted|upstream (?:connect|connection|request)|request buffer limit while retrying upstream)\b|}

(* providerErrorMessage: common error body layouts in priority order;
   a message must contain a non-space character. *)
let provider_error_message body =
  let non_blank = function
    | Some (Json.String s) when re_test {|\S|} s -> Some s
    | _ -> None
  in
  match json_of_string body with
  | None -> None
  | Some json ->
      let nested_error_message root =
        match Json.find "error" root with
        | Some (Json.Object _ as e) -> non_blank (Json.find "message" e)
        | _ -> None
      in
      let candidates =
        [
          (match json with Json.Object _ -> nested_error_message json | _ -> None);
          (match json with
           | Json.Array [ Json.Object _ as item ] -> nested_error_message item
           | _ -> None);
          (match json with Json.Object _ -> non_blank (Json.find "error" json) | _ -> None);
          (match json with Json.Object _ -> non_blank (Json.find "message" json) | _ -> None);
          (match json with Json.Object _ -> non_blank (Json.find "Message" json) | _ -> None);
          (match json with Json.Object _ -> non_blank (Json.find "detail" json) | _ -> None);
          (match json with
           | Json.Object _ -> (
               match Json.find "errors" json with
               | Some (Json.Array (Json.Object _ as first :: _)) ->
                   non_blank (Json.find "message" first)
               | _ -> None)
           | _ -> None);
        ]
      in
      List.find_map (fun x -> x) candidates

(* --- AIError reason (schema/errors.ts) --- *)

type reason = {
  tag : string;
  message : string;
  body : string option;
  http : http_context option;
  cause : string option;
  code : string option;
  retry_after_ms : int option;
  problem : string option;
  operation : string option;
  scope : string option;
  timeout_ms : int option;
  transport : string option;
  delivery : string option;
  provider : string option;
  route : string option;
  state : string option;
  job_id : string option;
  parameter : string option;
}

let make_reason tag message =
  {
    tag;
    message;
    body = None;
    http = None;
    cause = None;
    code = None;
    retry_after_ms = None;
    problem = None;
    operation = None;
    scope = None;
    timeout_ms = None;
    transport = None;
    delivery = None;
    provider = None;
    route = None;
    state = None;
    job_id = None;
    parameter = None;
  }

let retry_hint http =
  match http with
  | None -> None
  | Some h when h.status < 400 -> None
  | Some h -> (
      match List.assoc_opt "x-should-retry" h.headers with
      | Some "true" -> Some true
      | Some "false" -> Some false
      | _ -> None)

let contains_sub haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let is_retryable reason =
  match reason.tag with
  | "ProviderConfiguration" -> false
  | "QuotaExceeded" ->
      if Option.map (fun b -> contains_sub b "FreeLimitGoActiveError") reason.body = Some true then
        false
      else Option.value (retry_hint reason.http) ~default:false
  | "RateLimit" | "Provider" -> Option.value (retry_hint reason.http) ~default:true
  | "Timeout" -> Option.value (retry_hint reason.http) ~default:(reason.scope <> Some "poll")
  | "Network" ->
      Option.value (retry_hint reason.http)
        ~default:(reason.delivery <> Some "rejected"
                 && (reason.delivery <> Some "accepted" || reason.operation = Some "read"))
  | _ -> Option.value (retry_hint reason.http) ~default:false

let is_context_overflow reason = reason.tag = "ContextOverflow"

(* withContext: replace body/http; provider-reported reasons read their
   code from them when they have none (Network keeps its own code). *)
let with_context reason ?body ?http () =
  let next =
    {
      reason with
      body = (match body with Some _ -> body | None -> reason.body);
      http = (match http with Some _ -> http | None -> reason.http);
    }
  in
  let provider_reported =
    List.mem reason.tag
      [
        "RateLimit";
        "QuotaExceeded";
        "ContextOverflow";
        "PayloadTooLarge";
        "MediaLimit";
        "InvalidReasoning";
        "InvalidRequest";
        "Authentication";
        "ContentFilter";
        "Provider";
        "InvalidOutput";
      ]
  in
  if provider_reported && next.code = None then
    match reported_code next.body next.http with
    | Some code -> { next with code = Some code }
    | None -> next
  else next

let configuration_error provider message =
  { (make_reason "ProviderConfiguration" message) with provider = Some provider }

(* --- classifyProviderFailure --- *)

let classify_provider_failure ~message ?status ?raw_body ?data ?http ?retry_after_ms ?cause () =
  let details tag =
    {
      (make_reason tag message) with
      body = raw_body;
      http;
      cause;
      code = reported_code raw_body http;
    }
  in
  let body = Option.value raw_body ~default:"" in
  let codes =
    provider_codes data
    @ provider_codes (Some (Json.String body))
    @ provider_codes (Some (Json.String message))
    @ (match re_exec_captures gateway_code_label message with Some caps -> caps | None -> [])
    @ aws_error_type
        (Option.bind http (fun h -> List.assoc_opt "x-amzn-errortype" h.headers))
    |> List.map String.lowercase_ascii
  in
  let has code = List.mem code codes in
  let any_in set = List.exists (fun code -> List.mem code set) codes in
  let text =
    [ message; body ] |> List.filter (fun v -> v <> "") |> String.concat "\n"
  in
  let client_scoped =
    match status with None -> true | Some s -> s >= 400 && s < 500
  in
  let media_status =
    match status with None | Some 400 | Some 413 | Some 422 -> true | _ -> false
  in
  if
    media_status && not (has "throttlingexception")
    && (any_in media_limit_codes || is_media_limit text)
  then details "MediaLimit"
  else if
    status <> Some 429 && not (has "throttlingexception")
    && (has "request_too_large" || has "user_request_timeout" || is_payload_too_large text)
  then details "PayloadTooLarge"
  else if
    client_scoped
    && (has "context_length_exceeded" || has "model_context_window_exceeded"
       || (status <> Some 429 && not (has "throttlingexception")
          && is_context_overflow_message text))
  then details "ContextOverflow"
  else if status = Some 413 then details "PayloadTooLarge"
  else if client_scoped && status <> Some 429 && re_test thinking_signature_text message then
    details "InvalidReasoning"
  else if any_in content_policy_codes || (client_scoped && re_test content_policy_text message)
  then details "ContentFilter"
  else if
    status = Some 402 || any_in quota_codes
    || (status = Some 429 && re_test quota_text text)
  then { (details "QuotaExceeded") with retry_after_ms }
  else if
    status = Some 401 || status = Some 403 || any_in auth_codes
    || (status = Some 400 && re_test auth_text text)
  then details "Authentication"
  else if
    status = Some 429
    || List.exists
         (fun code ->
           contains_sub code "rate_limit" || code = "too_many_requests"
           || code = "throttlingexception")
         codes
    || re_test rate_limit_text text
  then { (details "RateLimit") with retry_after_ms }
  else if
    status = Some 408 || status = Some 409
    || (match status with Some s -> s >= 500 | None -> false)
    || ((match status with None -> true | Some s -> s < 400)
       && ((not (any_in invalid_request_codes)) && re_test server_error_text text
          || List.exists
               (fun code ->
                 List.mem code server_codes || contains_sub code "exhausted"
                 || contains_sub code "unavailable")
               codes))
  then { (details "Provider") with problem = Some "internal"; retry_after_ms }
  else if any_in invalid_request_codes then details "InvalidRequest"
  else if match status with Some s -> s >= 400 && s < 500 | None -> false then
    details "InvalidRequest"
  else { (details "Provider") with problem = Some "unknown" }

(* The replica's flat problem string for a classified reason. *)
let problem_of_reason reason =
  match reason.tag with
  | "ContextOverflow" -> "context-overflow"
  | "PayloadTooLarge" -> "payload-too-large"
  | "MediaLimit" -> "media-limit"
  | "InvalidReasoning" -> "invalid-reasoning"
  | "InvalidRequest" -> "invalid-request"
  | "Authentication" -> "auth"
  | "ContentFilter" -> "content-policy"
  | "QuotaExceeded" -> "quota"
  | "RateLimit" -> "rate-limit"
  | "Provider" -> Option.value reason.problem ~default:"unknown"
  | "InvalidOutput" -> "invalid-output"
  | "Unsupported" -> "unsupported"
  | "ProviderConfiguration" -> "configuration"
  | _ -> "unknown"
