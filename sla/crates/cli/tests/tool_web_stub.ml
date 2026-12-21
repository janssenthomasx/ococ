module Webfetch = struct let url_parameter="URL to fetch" let format_parameter="markdown" let timeout_parameter="timeout seconds" end
module Websearch = struct
  let query_parameter="Search query"
  type error = Provider_required | Provider_not_found of string | Disabled | Request of { provider_id : string; message : string }
  type selection = Cancelled | Already_selected | Disable | Random | Provider of string
  type input = { query : string }
  type failure = { type_ : string; message : string; provider : string option }
  type search_result = { url : string; title : string option; content : string option; published : float option }
  type execute_result = { content : Message.tool_content list; output : search_result list; metadata_provider : string }
  let execute_full ~authorize:_ ~search:_ ~select_provider:_ ~persist_selection:_ _input : (execute_result, failure) result = Error { type_=""; message=""; provider=None }
end
type permission_request = { action : string; resources : string list }
