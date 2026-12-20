(* Mirror stub for lib/tool_bash.ml: scripted leaf.
   Authorizes shell requests (a second request when the
   command contains "DENY2"); "INT" reports interrupted
   metadata then fails; "ERR" fails; otherwise returns
   a scripted output record echoing every execute
   argument so the tool loop's wiring is observable.
   Constants are the real values. *)

let name = "shell"
let id = "opencode.tool.shell"
let default_timeout_ms = 2 * 60 * 1_000
let max_timeout_ms = 10 * 60 * 1_000
let codemode_timeout_ms = 10 * 60 * 1_000
let codemode_max_timeout_ms = 2 * 60 * 60 * 1_000

let description ?shell:_ ?persistent:_ () = "Run a shell command (stub)."
let codemode_description ?shell:_ ?timeout:_ ?persistent:_ () =
  "Run a shell command (stub codemode)."

type input = {
  command : string;
  workdir : string option;
  timeout : int option;
  background : bool option;
}

type status = Completed | Running

type output = {
  status : status;
  exit_code : int option;
  signal : string option;
  truncated : bool;
  full_output_path : string option;
  shell_id : string option;
  pid : int option;
  wall_time_seconds : float;
  output : string;
  timeout : bool;
}

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
  metadata : (string * string) list;
}

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m = 0 || go 0

let to_model_content ?(wait = false) ?killed:_ (output : output) timeout_ms =
  match output.status with
  | Running -> [ output.output; "BGHINT wait=" ^ (if wait then "true" else "false") ]
  | Completed ->
      let text =
        if output.output = "" then "(no output)" else output.output
      in
      text
      :: (if output.timeout then
            [ "timed out after " ^ string_of_int timeout_ms ^ "ms" ]
          else [])

let execute ~authorize ~cwd ?session_id ?(extra_env = []) ?shell
    ?(has_shell_deny = false) ?(persistent = false) ?(subagent_join = false)
    ?(automation = false) ?(codemode = false) ?(codemode_timeout = false)
    ?(wait = false) ?max_lines ?max_bytes ?(on_interrupted = fun _ -> ())
    ?(cancelled = fun () -> false) (input : input) =
  if contains input.command "SLOW" then Thread.delay 0.03;
  let requests =
    {
      action = "shell";
      resources = [ input.command ];
      save = Some [ "*" ];
      metadata = [ ("command", input.command) ];
    }
    ::
    (if contains input.command "DENY2" then
       [
         {
           action = "shell";
           resources = [ "second" ];
           save = Some [ "*" ];
           metadata = [ ("command", "second") ];
         };
       ]
     else [])
  in
  let rec authorize_all = function
    | [] -> Ok ()
    | request :: rest -> (
        match authorize request with
        | Ok () -> authorize_all rest
        | Error _ as error -> error)
  in
  match authorize_all requests with
  | Error _ as error -> error
  | Ok () ->
      if cancelled () then
        Error "Command interrupted by the user before it started."
      else if contains input.command "INT" then begin
        on_interrupted [ ("reason", Message.String "user") ];
        Error "shell interrupted"
      end
      else if contains input.command "ERR" then Error "shell failed"
      else
        let bool_text b = if b then "true" else "false" in
        let opt_int = function
          | None -> "-"
          | Some n -> string_of_int n
        in
        let env_text =
          String.concat ","
            (List.map (fun (k, v) -> k ^ "=" ^ v) extra_env)
        in
        let text =
          "out:" ^ input.command ^ " cwd=" ^ cwd ^ " wd="
          ^ Option.value input.workdir ~default:"-"
          ^ " env=[" ^ env_text ^ "] shell="
          ^ Option.value shell ~default:"-"
          ^ " deny=" ^ bool_text has_shell_deny
          ^ " persist=" ^ bool_text persistent
          ^ " join=" ^ bool_text subagent_join
          ^ " auto=" ^ bool_text automation
          ^ " cm=" ^ bool_text codemode
          ^ " cmt=" ^ bool_text codemode_timeout
          ^ " wait=" ^ bool_text wait
          ^ " maxl=" ^ opt_int max_lines
          ^ " maxb=" ^ opt_int max_bytes
          ^ " sess=" ^ Option.value session_id ~default:"-"
          ^ " bg=" ^ bool_text (Option.value input.background ~default:false)
        in
        let running =
          Option.value input.background ~default:false
          || contains input.command "BG"
        in
        Ok
          {
            status = (if running then Running else Completed);
            exit_code =
              (if contains input.command "SIGNAL" then None
               else if contains input.command "EXIT3" then Some 3
               else Some 0);
            signal =
              (if contains input.command "SIGNAL" then Some "SIGTERM"
               else None);
            truncated = contains input.command "TRUNC";
            full_output_path =
              (if contains input.command "TRUNC" then Some "/tmp/out"
               else None);
            shell_id = (if running then Some "sh_1" else None);
            pid = (if contains input.command "PID" then Some 4242 else None);
            wall_time_seconds =
              (if contains input.command "WALL" then 1.5 else 0.25);
            output = (if contains input.command "EMPTYOUT" then "" else text);
            timeout = contains input.command "TIMEOUT";
          }
