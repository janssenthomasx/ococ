let trim = String.trim

let default_responder _session user_text =
  "(streaming turn not yet implemented) received: " ^ user_text

let print_history output session =
  match Session.history session with
  | [] -> output_string output "(history empty)\n"
  | messages ->
      List.iter
        (fun (m : Session.message) ->
          Printf.fprintf output "%s: %s\n"
            (Session.role_to_string m.role) m.content)
        messages

let help_text =
  String.concat "\n"
    [
      "Session commands:";
      "  /help     Show this help";
      "  /history  Show conversation history";
      "  /clear    Clear conversation history";
      "  /exit     Exit (also /quit, Ctrl-D)";
      "Any other line is sent as a user message.";
      "";
    ]

(* Session loop. [responder] is the seam where segment 4 plugs in the
   streaming model turn; it receives the session (already containing the
   new user message) and the user text, and returns assistant text. *)
let run_with ~input ~output ?(responder = default_responder) session =
  Printf.fprintf output "ocaml-opencode session %s\n" (Session.id session);
  output_string output "Type /help for commands, /exit to quit.\n";
  let rec loop () =
    output_string output "> ";
    flush output;
    match input_line input with
    | exception End_of_file ->
        output_string output "\n";
        flush output;
        0
    | line -> (
        let text = trim line in
        match text with
        | "" -> loop ()
        | "/exit" | "/quit" -> 0
        | "/help" ->
            output_string output help_text;
            loop ()
        | "/history" ->
            print_history output session;
            loop ()
        | "/clear" ->
            Session.clear session;
            output_string output "(history cleared)\n";
            loop ()
        | _ when String.length text > 0 && text.[0] = '/' ->
            Printf.fprintf output "unknown command: %s\n" text;
            loop ()
        | _ ->
            Session.add_user session text;
            let reply = responder session text in
            Session.add_assistant session reply;
            Printf.fprintf output "%s\n" reply;
            flush output;
            loop ())
  in
  loop ()

let run () =
  let session =
    Session.create
      (Printf.sprintf "ses_%d" (int_of_float (Unix.time ())))
  in
  run_with ~input:stdin ~output:stdout session
