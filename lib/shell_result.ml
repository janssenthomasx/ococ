(* shell/result.ts (ShellResult): what the model and the user read for
   a finished, killed or interrupted shell command. *)

type info = {
  id : string;
  status : string; (* running | completed | killed | timeout | ... *)
  command : string;
  cwd : string;
  shell : string;
  file : string;
  exit : int option;
  signal : string option;
}

type capture = { output : string; truncated : bool; killed : string option }

type result = { info : info; capture : capture option }

type output = {
  output : string;
  truncated : bool;
  exit : int option;
  signal : string option;
  timeout : bool;
  killed : string option;
}

(* What the model reads for a command that printed nothing; the output
   itself stays empty. A failed exit has its own notice. *)
let no_output exit = if exit = Some 0 then "(no output, exit code 0)" else "(no output)"

let missing = "Shell command output is no longer available."

(* Shell.Output shape: cursor/size are byte lengths. *)
type unavailable_output = {
  unavailable_output : string;
  cursor : int;
  size : int;
  unavailable_truncated : bool;
}

let unavailable =
  {
    unavailable_output = missing;
    cursor = String.length missing;
    size = String.length missing;
    unavailable_truncated = false;
  }

let output result =
  {
    output =
      (match result.capture with
      | Some capture -> capture.output
      | None -> unavailable.unavailable_output);
    truncated =
      (match result.capture with Some capture -> capture.truncated | None -> false);
    exit = result.info.exit;
    signal = result.info.signal;
    timeout = result.info.status = "timeout";
    killed =
      (match result.capture with Some capture -> capture.killed | None -> None);
  }

type interrupted = { output : string; notice : string; message : string }

(* What the model gets for a command stopped because the user
   interrupted its call (message): the output so far, where the full
   output is, and the shell ID, even when the output fits (which
   [output] leaves unsaid). [output] and [notice] are its two parts,
   so a renderer can show the output like a finished call's, then the
   notice. *)
let interrupted result =
  let stopping =
    if result.info.status = "running" then "; it is still being stopped" else ""
  in
  let stopped =
    Printf.sprintf "Command interrupted by the user (shell ID: %s)%s." result.info.id
      stopping
  in
  let output, notice =
    match result.capture with
    | None -> (unavailable.unavailable_output, stopped)
    | Some capture when capture.truncated -> (capture.output, stopped)
    | Some capture when capture.output = "" ->
        ("", Printf.sprintf "[no output; output file: %s]\n\n%s" result.info.file stopped)
    | Some capture ->
        let trimmed =
          let text = capture.output in
          if String.length text > 0 && text.[String.length text - 1] = '\n' then
            String.sub text 0 (String.length text - 1)
          else text
        in
        (trimmed, Printf.sprintf "[full output saved to %s]\n\n%s" result.info.file stopped)
  in
  {
    output;
    notice;
    message = (if output <> "" then output ^ "\n\n" ^ notice else notice);
  }

(* os.constants.signals on Linux. *)
let signal_number = function
  | "SIGHUP" -> Some 1
  | "SIGINT" -> Some 2
  | "SIGQUIT" -> Some 3
  | "SIGILL" -> Some 4
  | "SIGTRAP" -> Some 5
  | "SIGABRT" | "SIGIOT" -> Some 6
  | "SIGBUS" -> Some 7
  | "SIGFPE" -> Some 8
  | "SIGKILL" -> Some 9
  | "SIGUSR1" -> Some 10
  | "SIGSEGV" -> Some 11
  | "SIGUSR2" -> Some 12
  | "SIGPIPE" -> Some 13
  | "SIGALRM" -> Some 14
  | "SIGTERM" -> Some 15
  | "SIGSTKFLT" -> Some 16
  | "SIGCHLD" -> Some 17
  | "SIGCONT" -> Some 18
  | "SIGSTOP" -> Some 19
  | "SIGTSTP" -> Some 20
  | "SIGTTIN" -> Some 21
  | "SIGTTOU" -> Some 22
  | "SIGURG" -> Some 23
  | "SIGXCPU" -> Some 24
  | "SIGXFSZ" -> Some 25
  | "SIGVTALRM" -> Some 26
  | "SIGPROF" -> Some 27
  | "SIGWINCH" -> Some 28
  | "SIGIO" | "SIGPOLL" | "SIGLOST" -> Some 29
  | "SIGPWR" -> Some 30
  | "SIGSYS" | "SIGUNUSED" -> Some 31
  | _ -> None

(* A signal reads as the shell's 128 + signal number convention,
   followed by its name. *)
let exit_code (output : output) =
  match output.exit with
  | Some exit -> string_of_int exit
  | None -> (
      match output.signal with
      | None -> "unknown"
      | Some signal -> (
          match signal_number signal with
          | None -> "unknown"
          | Some number -> Printf.sprintf "%d (%s)" (128 + number) signal))

let notice ?timeout_ms (output : output) =
  match output.killed with
  | Some killed -> Some killed
  | None ->
      if output.timeout then
        let after =
          match timeout_ms with
          | Some timeout when timeout <> 0 ->
              let seconds = float_of_int timeout /. 1000. in
              let rendered =
                if Float.is_integer seconds then string_of_int (int_of_float seconds)
                else
                  let text = Printf.sprintf "%g" seconds in
                  text
              in
              Printf.sprintf " after %s seconds" rendered
          | _ -> ""
        in
        Some
          (Printf.sprintf
             "Command timed out%s. If it needs longer and isn't waiting for input, \
              rerun with a larger timeout.\nExit code: %s"
             after (exit_code output))
      else if output.signal <> None || (output.exit <> None && output.exit <> Some 0)
      then Some (Printf.sprintf "Exit code: %s" (exit_code output))
      else None

(* Metadata entries in the original's insertion order; absent fields
   are omitted, killed collapses to [true]. *)
let metadata (output : output) =
  [ ("truncated", Json.Bool output.truncated) ]
  @ (match output.exit with
    | Some exit -> [ ("exit", Json.Number (string_of_int exit)) ]
    | None -> [])
  @ (match output.signal with
    | Some signal -> [ ("signal", Json.String signal) ]
    | None -> [])
  @ (if output.timeout then [ ("timeout", Json.Bool true) ] else [])
  @ (match output.killed with Some _ -> [ ("killed", Json.Bool true) ] | None -> [])

(* A command can print text that looks like an exit notice. Keep the
   boundary between the command's own text and the notice the shell
   appended. Length is JS string length (UTF-16 code units). *)
let utf16_length s =
  let length = String.length s in
  let rec go i acc =
    if i >= length then acc
    else
      let b = Char.code s.[i] in
      if b < 0x80 then go (i + 1) (acc + 1)
      else if b < 0xE0 then go (i + 2) (acc + 1)
      else if b < 0xF0 then go (i + 3) (acc + 1)
      else go (i + 4) (acc + 2)
  in
  go 0 0

let background_metadata (output : output) =
  let text = if output.output <> "" then output.output else no_output output.exit in
  [ ("outputLength", Json.Number (string_of_int (utf16_length text))) ]

(* session/background-result.ts render. *)
let background_render attributes body =
  Printf.sprintf "<background-result %s>\n%s\n</background-result>" attributes body

type notification = { text : string; metadata : (string * Json.t) list }

let notification ~shell_id ?job_id ~command ~state ~text ?output () =
  {
    text =
      background_render
        (Printf.sprintf "kind=\"shell\" id=\"%s\" state=\"%s\" command=\"%s\""
           (match job_id with Some job_id -> job_id | None -> shell_id)
           state command)
        text;
    metadata =
      [ ("source", Json.String "shell"); ("shellID", Json.String shell_id) ]
      @ (match job_id with Some job_id -> [ ("jobID", Json.String job_id) ] | None -> [])
      @ [ ("state", Json.String state) ]
      @ (match output with Some output -> metadata output | None -> [])
      @ (match (job_id, output) with
        | Some _, Some output -> background_metadata output
        | _ -> []);
  }

let user_notification result =
  let captured = output result in
  let status =
    if result.info.status = "killed" then Some "Cancelled"
    else if captured.exit = Some 0 then None
    else
      Some
        (match notice captured with
        | Some notice -> notice
        | None -> "Exit code: unknown")
  in
  let body =
    [ Some (if captured.output <> "" then captured.output else no_output captured.exit); status ]
    |> List.filter_map (fun item -> item)
    |> List.filter (fun item -> item <> "")
    |> String.concat "\n\n"
  in
  let message =
    notification ~shell_id:result.info.id ~command:result.info.command
      ~state:(if result.info.status = "killed" then "cancelled" else "completed")
      ~text:body ~output:captured ()
  in
  {
    message with
    text = "The following shell command was executed by the user:\n" ^ message.text;
  }
