type codemode_option = Direct | Codemode | Full_codemode
type definition = { name : string; id : string; description : string; codemode_description : string option; permission_action : string; codemode : codemode_option; namespace : string option; leaf_name : string; idempotent : bool; pinned : bool; async_ : bool option; native : Message.json option; freeform : Ai_freeform.format option }
let def name codemode = { name; id="opencode.tool."^name; description="desc:"^name; codemode_description=None; permission_action=name; codemode; namespace=None; leaf_name=name; idempotent=false; pinned=false; async_=None; native=None; freeform=None }
let registry = [ def "read" Full_codemode; def "glob" Direct; def "grep" Direct; def "edit" Full_codemode; def "write" Full_codemode; def "patch" Full_codemode; def "shell" Full_codemode; def "question" Direct; def "subagent" Direct; def "todowrite" Direct; def "webfetch" Direct; def "websearch" Direct; def "skill" Direct; def "wait" Direct; def "cancel" Direct; def "request_secret" Direct; def "cd" Direct; def "classify" Direct; def "generate_image" Direct; def "generate_video" Direct ]
let qualified_path d = match d.namespace with Some ns -> ns ^ "." ^ d.leaf_name | None -> d.name
type outcome = Completed of { content : Message.tool_content list; metadata : (string * Message.json) list option; output : Message.json option } | Failed of Message.error | Declined
type call = { id : string; name : string; input : Message.json }
let call ~id ~name input = { id; name; input }
type settled = { outcome : outcome }
type context = { session_id : string; message_id : string option; parent_call_id : string option ref; progress : (id:string -> (string * Message.json) list -> unit) option; codemode : bool }
let execute_call _context _call = { outcome = Declined }
let declined_error : Message.error = { Message.type_="declined"; message="declined"; status=None; retryAfterMs=None }
let failed _call _kind _message = { outcome = Declined }
let settle _call outcome = { outcome }
let execute_hook : (context -> call -> settled) option ref = ref None
