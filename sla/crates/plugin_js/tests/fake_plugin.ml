(* Scripted fake plugin for the plugin_js differential.
   Speaks NDJSON on stdin/stdout like a real plugin, driven
   by a scenario file (argv[1]); every line read from stdin
   is appended to the recv log (argv[2]) so the oracle can
   print the host's outbound frames. With no argv (the
   spawn_ocaml built-in), answers one ping-style request.

   Directives (one per line):
     R            read one line from stdin, log it
                  (EOF: write <recvlog>.eof marker, exit 0)
     > TEXT       send TEXT + "\n" to stdout
     >> TEXT      send TEXT to stdout (no newline)
     E TEXT       write TEXT + "\n" to stderr
     E< TEXT      write TEXT to stderr (no newline)
     BIG n c      write n copies of char c to stdout
     EBIG n c     write n copies of char c to stderr
     DEEP n id    send {"id":id,"result":[[...]]} n brackets
     DEEPOBJ n id send {"id":id,"result":{"a":...1...}} n deep
     S ms         sleep ms milliseconds
     X code       exit with code
   TEXT unescapes: \n \r \t \\ \xNN. *)

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec loop offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      loop (offset + written)
  in
  loop 0

let hex_val c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> 0

let unescape text =
  let buf = Buffer.create (String.length text) in
  let len = String.length text in
  let rec loop i =
    if i < len then
      if text.[i] = '\\' && i + 1 < len then begin
        (match text.[i + 1] with
         | 'n' -> Buffer.add_char buf '\n'
         | 'r' -> Buffer.add_char buf '\r'
         | 't' -> Buffer.add_char buf '\t'
         | '\\' -> Buffer.add_char buf '\\'
         | 'x' when i + 3 < len ->
             Buffer.add_char buf
               (Char.chr ((hex_val text.[i + 2] * 16) + hex_val text.[i + 3]))
         | c -> Buffer.add_char buf c);
        loop (i + if text.[i + 1] = 'x' && i + 3 < len then 4 else 2)
      end
      else begin
        Buffer.add_char buf text.[i];
        loop (i + 1)
      end
  in
  loop 0;
  Buffer.contents buf

let write_big fd n c =
  let chunk = String.make 65536 c in
  let rec loop remaining =
    if remaining > 0 then begin
      let take = min remaining 65536 in
      write_all fd (if take = 65536 then chunk else String.make take c);
      loop (remaining - take)
    end
  in
  loop n

let () =
  let recvlog =
    if Array.length Sys.argv >= 3 then Sys.argv.(2) else "recv_builtin.log"
  in
  let log_ch =
    open_out_gen [ Open_append; Open_creat; Open_binary ] 0o644 recvlog
  in
  let args_ch = open_out (recvlog ^ ".args") in
  Array.iter
    (fun arg ->
      output_string args_ch arg;
      output_char args_ch '\n')
    Sys.argv;
  close_out args_ch;
  let read_line_log () =
    match input_line stdin with
    | line ->
        output_string log_ch line;
        output_char log_ch '\n';
        flush log_ch
    | exception End_of_file ->
        let marker = open_out (recvlog ^ ".eof") in
        close_out marker;
        close_out log_ch;
        exit 0
  in
  if Array.length Sys.argv < 2 then begin
    read_line_log ();
    write_all Unix.stdout "{\"id\":1,\"result\":{\"pong\":true}}\n";
    read_line_log ()
  end
  else begin
    let scenario_ch = open_in Sys.argv.(1) in
    let rec run () =
      match input_line scenario_ch with
      | exception End_of_file -> ()
      | line ->
          let len = String.length line in
          let starts prefix =
            len >= String.length prefix
            && String.sub line 0 (String.length prefix) = prefix
          in
          let rest prefix =
            String.sub line (String.length prefix)
              (len - String.length prefix)
          in
          let body prefix =
            let text = rest prefix in
            if String.length text > 0 && text.[0] = ' ' then
              String.sub text 1 (String.length text - 1)
            else text
          in
          if line = "" then ()
          else if line = "R" then read_line_log ()
          else if starts ">>" then write_all Unix.stdout (unescape (body ">>"))
          else if starts ">" then
            write_all Unix.stdout (unescape (body ">") ^ "\n")
          else if starts "E<" then write_all Unix.stderr (unescape (body "E<"))
          else if starts "E " then
            write_all Unix.stderr (unescape (rest "E ") ^ "\n")
          else if starts "EBIG " then begin
            match String.split_on_char ' ' (rest "EBIG ") with
            | [ n; c ] -> write_big Unix.stderr (int_of_string n) c.[0]
            | _ -> exit 99
          end
          else if starts "BIG " then begin
            match String.split_on_char ' ' (rest "BIG ") with
            | [ n; c ] -> write_big Unix.stdout (int_of_string n) c.[0]
            | _ -> exit 99
          end
          else if starts "DEEPOBJ " then begin
            match String.split_on_char ' ' (rest "DEEPOBJ ") with
            | [ n; id ] ->
                let n = int_of_string n in
                let buf = Buffer.create 64 in
                Buffer.add_string buf ("{\"id\":" ^ id ^ ",\"result\":");
                for _ = 1 to n do
                  Buffer.add_string buf "{\"a\":"
                done;
                Buffer.add_char buf '1';
                for _ = 1 to n do
                  Buffer.add_char buf '}'
                done;
                Buffer.add_string buf "}\n";
                write_all Unix.stdout (Buffer.contents buf)
            | _ -> exit 99
          end
          else if starts "DEEP " then begin
            match String.split_on_char ' ' (rest "DEEP ") with
            | [ n; id ] ->
                let n = int_of_string n in
                let buf = Buffer.create 64 in
                Buffer.add_string buf ("{\"id\":" ^ id ^ ",\"result\":");
                for _ = 1 to n do
                  Buffer.add_char buf '['
                done;
                for _ = 1 to n do
                  Buffer.add_char buf ']'
                done;
                Buffer.add_string buf "}\n";
                write_all Unix.stdout (Buffer.contents buf)
            | _ -> exit 99
          end
          else if starts "S " then
            Unix.sleepf (float_of_string (rest "S ") /. 1000.)
          else if starts "X " then begin
            close_out log_ch;
            Unix._exit (int_of_string (rest "X "))
          end
          else exit 99;
          run ()
    in
    run ();
    close_out log_ch
  end
