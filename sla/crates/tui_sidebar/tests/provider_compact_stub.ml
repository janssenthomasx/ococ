type api = Openai_responses | Azure_responses | Xai_responses
type config = { base_url : string; headers : (string*string) list; auth : Provider_transport.auth; timeouts : Provider_transport.timeouts; curl_path : string; encoding : Ai_core.Request_encoding.t option }
let default_config ~base_url = { base_url; headers=[]; auth=Provider_transport.No_auth; timeouts=Provider_transport.default_timeouts; curl_path="curl"; encoding=None }
let can_compact ~mechanism:_ _api = true
type checkpoint = { id : string }
type replacement = { items : Message.json list }
type response = { checkpoint : checkpoint; replacement : replacement; usage : Message.json option }
let compact _config _api ?mechanism:_ ?overlay:_ _request : ([ `Trigger of response | `Endpoint of response ], Provider_openai.error) result =
  Ok (`Trigger { checkpoint={ id="ckpt-1" }; replacement={ items=[] }; usage=None })
let checkpoint_json checkpoint = Message.Object [ ("type", Message.String "compaction"); ("id", Message.String checkpoint.id) ]
let replacement_window_json replacement = replacement.items
