type tokens = { input:float; output:float; reasoning:float;
                cache_read:float; cache_write:float }
type model_ref = { providerID:string; id:string }
type error_info = { type_:string; retryAfterMs:int option }
type json = Null | Bool of bool | Number of string | String of string
          | Array of json list | Object of (string * json) list
type tool_state = Completed of { input:(string * json) list; output:string }
                | Pending | Running | Error_state of string
type part = Text of string
          | Tool of { name:string; state:tool_state; call_id:string }
          | Other_part of string
type t = Assistant of { tokens:tokens option; cost:float option;
                        model:model_ref; content:part list;
                        error:error_info option; id:string }
       | User of { text:string; id:string }
       | Other of string
