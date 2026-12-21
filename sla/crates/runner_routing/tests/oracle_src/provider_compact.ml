(* Scripted-face Provider_compact. *)
type api = Openai_responses | Xai_responses | Azure_responses

let show_api = function
  | Openai_responses -> "openai_responses"
  | Xai_responses -> "xai_responses"
  | Azure_responses -> "azure_responses"

let can_compact ?mechanism api =
  Rrlog.logf "call.compact.can_compact mechanism=%s api=%s"
    (Rrlog.opt_s mechanism) (show_api api);
  Rrlog.pop_or "can_compact" "0" = "1"

type config = {
  base_url : string;
  headers : (string * string) list;
  auth : Provider_transport.auth;
  timeouts : Provider_transport.timeouts;
  curl_path : string;
  encoding : Ai_core.Request_encoding.t option;
}

let default_config ~base_url =
  {
    base_url;
    headers = [];
    auth = Provider_transport.No_auth;
    timeouts = Provider_transport.default_timeouts;
    curl_path = "curl";
    encoding = None;
  }

type checkpoint = { id : string; encrypted : string }
type replacement_message = { text : string }

type trigger_response = {
  checkpoint : checkpoint;
  usage : Turn.usage option;
}

type endpoint_response = {
  replacement : replacement_message list;
  usage : Turn.usage option;
}

(* Scripted compact: queue "compact" item
   "trigger:<id>|<encrypted>|<in>|<out>" /
   "endpoint:<text1>;<text2>|<in>|<out>" /
   "error:<problem>|<message>"; default trigger. *)
let compact config api ?mechanism ?overlay request =
  Rrlog.logf
    "call.compact.compact base_url=%s headers=[%s] auth=%s timeouts=%s \
     curl_path=%s encoding=%s api=%s mechanism=%s overlay=%s request={%s}"
    (Rrlog.esc config.base_url) (Rrlog.pairs_s config.headers)
    (Provider_transport.show_auth config.auth)
    (Provider_transport.show_timeouts config.timeouts)
    (Rrlog.esc config.curl_path)
    (Ai_core.Request_encoding.opt_s config.encoding)
    (show_api api) (Rrlog.opt_s mechanism) (Rrlog.json_opt_s overlay)
    (Provider_responses.show_request request);
  let usage item offset =
    match
      ( int_of_string_opt (Rrlog.field item offset),
        int_of_string_opt (Rrlog.field item (offset + 1)) )
    with
    | Some input, Some output -> Some { Turn.input; output }
    | _ -> None
  in
  match Rrlog.pop_or "compact" "trigger:chk|enc|10|5" with
  | item when Rrlog.starts_with "error:" item ->
      let rest = Rrlog.drop_prefix "error:" item in
      Error
        (Provider_openai.make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0) ())
  | item when Rrlog.starts_with "endpoint:" item ->
      let rest = Rrlog.drop_prefix "endpoint:" item in
      let texts = Rrlog.field rest 0 in
      Ok
        (`Endpoint
          {
            replacement =
              (if texts = "" then []
               else
                 List.map
                   (fun text -> { text })
                   (String.split_on_char ';' texts));
            usage = usage rest 1;
          })
  | item ->
      let rest =
        if Rrlog.starts_with "trigger:" item then
          Rrlog.drop_prefix "trigger:" item
        else item
      in
      Ok
        (`Trigger
          {
            checkpoint =
              { id = Rrlog.field rest 0; encrypted = Rrlog.field rest 1 };
            usage = usage rest 2;
          })

let checkpoint_json checkpoint =
  Rrlog.logf "call.compact.checkpoint_json id=%s encrypted=%s"
    (Rrlog.esc checkpoint.id) (Rrlog.esc checkpoint.encrypted);
  Message.Object
    [
      ("type", Message.String "compaction");
      ("id", Message.String checkpoint.id);
      ("encrypted_content", Message.String checkpoint.encrypted);
    ]

let replacement_window_json replacement =
  Rrlog.logf "call.compact.replacement_window_json count=%d"
    (List.length replacement);
  List.map
    (fun message ->
      Message.Object
        [
          ("role", Message.String "user");
          ("content", Message.String message.text);
        ])
    replacement
