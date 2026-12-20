type option_kind = OFile | OAgent | OSkill | OReference | OCommand
let option_kind_s = function OFile -> "file" | OAgent -> "agent"
  | OSkill -> "skill" | OReference -> "reference" | OCommand -> "command"
type option_entry = { display:string; value:string;
  description:string option; kind:option_kind; is_directory:bool;
  aliases:string list; queueable:bool; takes_arguments:bool;
  command_id:string option }
let option_entry_s o =
  Printf.sprintf "display=%s value=%s desc=%s kind=%s dir=%s aliases=[%s] queueable=%s takes_args=%s cmd=%s"
    (Twlog.esc o.display) (Twlog.esc o.value) (Twlog.opt_s o.description)
    (option_kind_s o.kind) (Twlog.bool_s o.is_directory)
    (Twlog.list_s o.aliases) (Twlog.bool_s o.queueable)
    (Twlog.bool_s o.takes_arguments) (Twlog.opt_s o.command_id)
type candidates = { files:option_entry list; agents:option_entry list;
  skills:option_entry list; references:option_entry list;
  commands:option_entry list }
let candidates_s c =
  let section name items =
    name ^ "=[" ^ String.concat ";" (List.map option_entry_s items) ^ "]" in
  String.concat " " [ section "files" c.files; section "agents" c.agents;
    section "skills" c.skills; section "refs" c.references;
    section "cmds" c.commands ]
let no_candidates = { files=[]; agents=[]; skills=[]; references=[];
                      commands=[] }
type mode = Normal | Shell_mode
let mode_s = function Normal -> "normal" | Shell_mode -> "shell"
type t = { text:string; cursor:int; anchor:int option; width:int;
           mode:mode; pasted:string list; mentions:string list }
let input_s i =
  Printf.sprintf "text=%s cursor=%d anchor=%s width=%d mode=%s pasted=[%s] mentions=[%s]"
    (Twlog.esc i.text) i.cursor (Twlog.int_opt_s i.anchor) i.width
    (mode_s i.mode) (Twlog.list_s i.pasted) (Twlog.list_s i.mentions)
let create ~width () =
  let i = { text=""; cursor=0; anchor=None; width; mode=Normal;
            pasted=[]; mentions=[] } in
  Twlog.logf "tui_input.create %s" (input_s i); i
let open_editor ~cwd ~suspend ~resume text =
  Twlog.logf "tui_input.open_editor cwd=%s text=%s" (Twlog.esc cwd)
    (Twlog.esc text);
  suspend ();
  let script = Twlog.pop_or "editor" "ok:edited" in
  resume ();
  if String.length script > 3 && String.sub script 0 3 = "ok:" then
    Ok (String.sub script 3 (String.length script - 3))
  else Error (String.sub script 4 (String.length script - 4))
let apply_editor_result input content =
  let result = { input with text=content; cursor=String.length content;
                            anchor=None } in
  Twlog.logf "tui_input.apply_editor_result input=%s content=%s -> %s"
    (input_s input) (Twlog.esc content) (input_s result);
  result
