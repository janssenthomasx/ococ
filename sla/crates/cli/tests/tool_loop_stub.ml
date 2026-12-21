type codemode_option = Direct | Codemode | Full_codemode
type definition = { name : string; id : string; description : string; codemode_description : string option; permission_action : string; codemode : codemode_option; namespace : string option; leaf_name : string; idempotent : bool; pinned : bool; async_ : bool option; native : Message.json option; freeform : Ai_freeform.format option }
let def name codemode = { name; id="opencode.tool."^name; description="desc:"^name; codemode_description=None; permission_action=name; codemode; namespace=None; leaf_name=name; idempotent=false; pinned=false; async_=None; native=None; freeform=None }
let registry = [ def "read" Full_codemode; def "glob" Direct; def "grep" Direct; def "edit" Full_codemode; def "write" Full_codemode; def "patch" Full_codemode; def "shell" Full_codemode; def "question" Direct; def "subagent" Direct; def "todowrite" Direct; def "webfetch" Direct; def "websearch" Direct; def "skill" Direct; def "wait" Direct; def "cancel" Direct; def "request_secret" Direct; def "cd" Direct; def "classify" Direct; def "generate_image" Direct; def "generate_video" Direct ]
let qualified_path d = match d.namespace with Some ns -> ns ^ "." ^ d.leaf_name | None -> d.name
type outcome = Completed of { content : Message.tool_content list; metadata : (string * Message.json) list option; output : Message.json option } | Failed of Message.error | Declined
type call = { id : string; name : string; input : Message.json }
let call ~id ~name input = { id; name; input }
type settled = { outcome : outcome; call : call; content : Message.assistant_content }
type context = { session_id : string; message_id : string option; parent_call_id : string option ref; progress : (id:string -> (string * Message.json) list -> unit) option; codemode : bool; mutable ask : Permission.request -> Permission.reply * string option; mutable saved : (string * string) list ref; mutable permission_scope : string option; policy : Permission.rule list; managed : unit -> Managed_policy.statement list; unattended : Permission.rule list option }
let execute_call _context call = { outcome = Declined; call; content = Message.Text { text=""; native=None } }
let declined_error : Message.error = { Message.type_="declined"; message="declined"; status=None; retryAfterMs=None }
let failed call _kind _message = { outcome = Declined; call; content = Message.Text { text=""; native=None } }
let settle call outcome = { outcome; call; content = Message.Text { text=""; native=None } }
let execute_hook : (context -> call -> settled) option ref = ref None
let rec message_json_of_json = function
  | Json.Null -> Message.Null | Json.Bool b -> Message.Bool b
  | Json.Number raw -> (match int_of_string_opt raw with Some n -> Message.Int n | None -> Message.Float (float_of_string raw))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_json_of_json items)
  | Json.Object fields -> Message.Object (List.map (fun (k,v) -> (k, message_json_of_json v)) fields)
let rec json_of_message_json = function
  | Message.Null -> Json.Null | Message.Bool b -> Json.Bool b
  | Message.Int n -> Json.Number (string_of_int n) | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message_json items)
  | Message.Object fields -> Json.Object (List.map (fun (k,v) -> (k, json_of_message_json v)) fields)
let json_of_message _message = Json.Object []
let names = List.map (fun (d:definition) -> d.name) registry
let max_steps_prompt = ""
type host_failure = { type_ : string; message : string; metadata : (string * Message.json) list option }
let host_failure ?(type_="") ?metadata message = { type_; message; metadata }
let invalid_arguments _name _issues _input = ""
exception Blocked_call of Permission.blocked
exception Corrected_call of string
exception Declined_call
let authorize _context _call ~action:_ ~resources:_ ~save:_ = true
let authorize_with_metadata _context _call ~action:_ ~resources:_ ~metadata:_ ~save:_ () = true
let make_context ~cwd:_ ~location:_ ~project_directory:_ ~subagent_join:_ ~codemode_shell_timeout:_ ~wait_offered:_ ~session_id ~permission_scope ~policy ~managed_fn ~ask ?saved ?last_step:_ ~formatter:_ ?on_save:_ ?progress:_ ?question_ask:_ ?subagent_handler:_ ?websearch_handler:_ ?skill_resolve:_ ?instruction_discover:_ ?wait_handler:_ ?cancel_handler:_ ?env_secret_handler:_ ?shell_env:_ ?redactor:_ ?namespace_handler:_ ?media_handler:_ ?cd_handler:_ ?classify_handler:_ ~todo_enabled:_ ~full_codemode:_ ~tool_output:_ ~shell_select:_ ~agent_id:_ ~home:_ ~simulated_tools:_ ?simulated_handler:_ ?ends_turn_tool:_ ?structured_output:_ () =
  { session_id; message_id=None; parent_call_id=ref None; progress=None; codemode=false; ask; saved=Option.value saved ~default:(ref []); permission_scope=Some permission_scope; policy; managed=managed_fn; unattended=None }

type turn_result = { settled : settled list; declined : bool; needs_continuation : bool }
let settle_turn _context _turn = { settled=[]; declined=false; needs_continuation=false }
let tool_result_json _settled = Message.Object []
