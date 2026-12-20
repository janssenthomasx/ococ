module Websearch = struct
  type search_result = {
    url : string;
    title : string option;
    content : string option;
    published : float option; (* epoch milliseconds *)
  }

  type response = { provider_id : string; results : search_result list }
  type search_error =
    | Provider_required
    | Provider_not_found of string
    | Disabled
    | Request of {
        provider_id : string;
        status : int option;
        mcp_message : string option;
      }
end
