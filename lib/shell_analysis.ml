(* Shell static analysis for permission requests, mirroring opencode's
   packages/core/src/shell/{scan,parse,permissions}.ts (read as plain
   text). The scanner extracts every simple command that can run --
   including nested command/process substitutions, heredoc
   substitutions, compound bodies and redirect targets -- as a
   permission resource, plus static [cd]-family directory targets for
   the external_directory check. Commands the scanner cannot analyze
   are [Opaque reason]; permissions.ts then asks for the exact command
   and any directory without saving, or refuses outright when a shell
   deny rule could be bypassed.

   This is the POSIX/bash/zsh surface. PowerShell scanning
   (scanPowerShell) is not ported; see the gap note in the test file. *)

type command = {
  resource : string;
  words : string list;
  raw_words : string list;
  declaration : bool;
  redirect_word_count : int option;
  redirect_prefix_end : int option;
}

type scan_result = Scanned of command list | Opaque of string

type parsed_command = { resource : string; save : string }
type parsed = { commands : parsed_command list; directories : string list }
type parse_result = Parsed of parsed | Opaque_parse of string

let max_input_length = 64 * 1024
let max_depth = 32

let declarations =
  [ "declare"; "typeset"; "export"; "readonly"; "local"; "unset"; "unsetenv" ]

let cwd_commands =
  [ "cd"; "chdir"; "popd"; "pushd"; "push-location"; "set-location" ]

(* ---------- scanner ---------- *)

exception Opaque_exn of string

let opaque reason = raise (Opaque_exn reason)

type state = {
  input : string;
  n : int;
  mutable pos : int;
  mutable commands : command list; (* reversed *)
  mutable heredocs : (string * bool) list; (* delimiter, quoted *)
}

let peek st = if st.pos < st.n then Some st.input.[st.pos] else None
let peek_at st k =
  if st.pos + k < st.n then Some st.input.[st.pos + k] else None

let starts_with st s =
  let m = String.length s in
  st.pos + m <= st.n && String.sub st.input st.pos m = s

let is_blank = function ' ' | '\t' -> true | _ -> false
let is_name_start c =
  (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c = '_'

let is_name_char c = is_name_start c || (c >= '0' && c <= '9')

let trim s =
  let n = String.length s in
  let i = ref 0 and j = ref n in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\n') do
    incr i
  done;
  while !j > !i && (s.[!j - 1] = ' ' || s.[!j - 1] = '\t' || s.[!j - 1] = '\n')
  do
    decr j
  done;
  String.sub s !i (!j - !i)

(* Find the matching close paren for a substitution starting just after
   the opening paren; returns index of the close. Quote/escape aware,
   nested parens counted. *)
let find_close_paren st start =
  let depth = ref 1 in
  let i = ref start in
  let quote = ref None in
  while !i < st.n && !depth > 0 do
    let c = st.input.[!i] in
    (match !quote with
     | Some '\'' -> if c = '\'' then quote := None
     | Some '"' ->
         if c = '\\' then incr i else if c = '"' then quote := None
     | _ -> (
         match c with
         | '\\' -> incr i
         | '\'' -> quote := Some '\''
         | '"' -> quote := Some '"'
         | '(' -> incr depth
         | ')' -> decr depth
         | _ -> ()));
    if !depth > 0 then incr i
  done;
  if !depth > 0 then opaque "command-substitution";
  !i

let find_close_brace st start =
  let depth = ref 1 in
  let i = ref start in
  let quote = ref None in
  while !i < st.n && !depth > 0 do
    let c = st.input.[!i] in
    (match !quote with
     | Some '\'' -> if c = '\'' then quote := None
     | Some '"' ->
         if c = '\\' then incr i else if c = '"' then quote := None
     | _ -> (
         match c with
         | '\\' -> incr i
         | '\'' -> quote := Some '\''
         | '"' -> quote := Some '"'
         | '{' -> incr depth
         | '}' -> decr depth
         | _ -> ()));
    if !depth > 0 then incr i
  done;
  if !depth > 0 then opaque "invalid-structure";
  !i

let rec scan_string ~depth input =
  if String.length input > max_input_length then Opaque "invalid-structure"
  else if depth > max_depth then Opaque "command-substitution"
  else
    let st =
      {
        input;
        n = String.length input;
        pos = 0;
        commands = [];
        heredocs = [];
      }
    in
    try
      scan_list st ~depth ~stop:[];
      skip_separators st;
      if st.pos < st.n then opaque "invalid-structure";
      Scanned (List.rev st.commands)
    with Opaque_exn reason -> Opaque reason

(* Scan a nested command string and append its commands. *)
and scan_nested _st ~depth text =
  match scan_string ~depth:(depth + 1) text with
  | Opaque reason -> opaque reason
  | Scanned commands ->
      (* nested commands keep their order after the owning command;
         they are collected separately by the caller via a marker *)
      commands

and skip_blanks st =
  while
    match peek st with
    | Some c when is_blank c -> true
    | Some '\\' -> peek_at st 1 = Some '\n'
    | _ -> false
  do
    if peek st = Some '\\' then st.pos <- st.pos + 2 else st.pos <- st.pos + 1
  done

and skip_comment st =
  (* at '#', only a comment at a word boundary; caller ensures that *)
  while match peek st with Some '\n' | None -> false | Some _ -> true do
    st.pos <- st.pos + 1
  done

and skip_separators st =
  let rec go () =
    skip_blanks st;
    match peek st with
    | Some '#' ->
        skip_comment st;
        go ()
    | Some ';'
      when peek_at st 1 <> Some ';' && peek_at st 1 <> Some '&'
           && peek_at st 1 <> Some '|' ->
        st.pos <- st.pos + 1;
        go ()
    | Some '\n' ->
        st.pos <- st.pos + 1;
        consume_heredocs st;
        go ()
    | Some '&' when peek_at st 1 <> Some '&' && peek_at st 1 <> Some '>' ->
        st.pos <- st.pos + 1;
        go ()
    | _ -> ()
  in
  go ()

(* After a newline, heredoc bodies follow in order. Unquoted heredocs
   evaluate substitutions; those nested commands are permission
   resources too. *)
and consume_heredocs st =
  let pending = st.heredocs in
  st.heredocs <- [];
  List.iter
    (fun (delimiter, quoted) ->
      let rec lines () =
        if st.pos >= st.n then opaque "heredoc";
        let line_start = st.pos in
        while match peek st with Some '\n' | None -> false | Some _ -> true do
          st.pos <- st.pos + 1
        done;
        let line = String.sub st.input line_start (st.pos - line_start) in
        if peek st = Some '\n' then st.pos <- st.pos + 1;
        let stripped =
          let s = trim line in
          s
        in
        if stripped = delimiter then ()
        else begin
          if not quoted then extract_substitutions st line;
          lines ()
        end
      in
      lines ())
    pending

and extract_substitutions st text =
  let n = String.length text in
  let i = ref 0 in
  while !i < n do
    if text.[!i] = '\\' then i := !i + 2
    else if !i + 1 < n && text.[!i] = '$' && text.[!i + 1] = '(' then begin
      let sub = { input = text; n; pos = !i + 2; commands = []; heredocs = [] } in
      let close = find_close_paren sub (!i + 2) in
      let inner = String.sub text (!i + 2) (close - (!i + 2)) in
      let nested = scan_nested st ~depth:0 inner in
      st.commands <- List.rev_append nested st.commands;
      i := close + 1
    end
    else if text.[!i] = '`' then begin
      match String.index_from_opt text (!i + 1) '`' with
      | None -> opaque "unterminated-quote"
      | Some close ->
          let inner = String.sub text (!i + 1) (close - !i - 1) in
          let nested = scan_nested st ~depth:0 inner in
          st.commands <- List.rev_append nested st.commands;
          i := close + 1
    end
    else incr i
  done

(* Read one word. Returns (cooked, raw, nested commands).
   Cooked value: quotes removed, escapes resolved, expansions kept
   verbatim (they are not static). *)
and read_word st ~depth =
  let start = st.pos in
  let cooked = Buffer.create 16 in
  let nested = ref [] in
  let rec go () =
    match peek st with
    | None -> ()
    | Some c when is_blank c || c = '\n' || c = ';' || c = '|' || c = '&'
                  || c = '(' || c = ')' || c = '<' || c = '>' ->
        (* '<(' / '>(' process substitution is part of a word *)
        if (c = '<' || c = '>') && peek_at st 1 = Some '(' then begin
          let open_pos = st.pos + 2 in
          let close = find_close_paren st open_pos in
          let inner = String.sub st.input open_pos (close - open_pos) in
          nested := !nested @ scan_nested st ~depth inner;
          Buffer.add_substring cooked st.input st.pos (close + 1 - st.pos);
          st.pos <- close + 1;
          go ()
        end
    | Some '#' when st.pos = start -> ()
    | Some '\\' -> (
        match peek_at st 1 with
        | None -> opaque "unterminated-escape"
        | Some '\n' ->
            st.pos <- st.pos + 2;
            go ()
        | Some c ->
            Buffer.add_char cooked c;
            st.pos <- st.pos + 2;
            go ())
    | Some '\'' ->
        st.pos <- st.pos + 1;
        let rec single () =
          match peek st with
          | None -> opaque "unterminated-quote"
          | Some '\'' -> st.pos <- st.pos + 1
          | Some c ->
              Buffer.add_char cooked c;
              st.pos <- st.pos + 1;
              single ()
        in
        single ();
        go ()
    | Some '"' ->
        st.pos <- st.pos + 1;
        let rec double () =
          match peek st with
          | None -> opaque "unterminated-quote"
          | Some '"' -> st.pos <- st.pos + 1
          | Some '\\' -> (
              match peek_at st 1 with
              | Some (('$' | '`' | '"' | '\\') as c) ->
                  Buffer.add_char cooked c;
                  st.pos <- st.pos + 2;
                  double ()
              | Some '\n' ->
                  st.pos <- st.pos + 2;
                  double ()
              | _ ->
                  Buffer.add_char cooked '\\';
                  st.pos <- st.pos + 1;
                  double ())
          | Some '$' when peek_at st 1 = Some '(' ->
              read_dollar_paren st ~depth cooked nested;
              double ()
          | Some '`' ->
              read_backtick st ~depth cooked nested;
              double ()
          | Some '$' when peek_at st 1 = Some '{' ->
              read_dollar_brace st ~depth cooked nested;
              double ()
          | Some c ->
              Buffer.add_char cooked c;
              st.pos <- st.pos + 1;
              double ()
        in
        double ();
        go ()
    | Some '$' when peek_at st 1 = Some '\'' ->
        (* ANSI-C quoting *)
        st.pos <- st.pos + 2;
        let rec ansi () =
          match peek st with
          | None -> opaque "unterminated-quote"
          | Some '\'' -> st.pos <- st.pos + 1
          | Some '\\' -> (
              match peek_at st 1 with
              | None -> opaque "unterminated-escape"
              | Some c ->
                  let decoded =
                    match c with
                    | 'n' -> '\n'
                    | 't' -> '\t'
                    | 'r' -> '\r'
                    | 'a' -> '\007'
                    | 'b' -> '\008'
                    | 'e' | 'E' -> '\027'
                    | 'f' -> '\012'
                    | 'v' -> '\011'
                    | 'x' ->
                        let hex = ref 0 in
                        let k = ref 0 in
                        while
                          !k < 2
                          &&
                          match peek_at st (2 + !k) with
                          | Some h ->
                              (h >= '0' && h <= '9')
                              || (h >= 'a' && h <= 'f')
                              || (h >= 'A' && h <= 'F')
                          | None -> false
                        do
                          let h = st.input.[st.pos + 2 + !k] in
                          let v =
                            if h >= '0' && h <= '9' then Char.code h - 48
                            else if h >= 'a' && h <= 'f' then Char.code h - 87
                            else Char.code h - 55
                          in
                          hex := (!hex * 16) + v;
                          incr k
                        done;
                        st.pos <- st.pos + !k;
                        Char.chr (!hex land 0xff)
                    | other -> other
                  in
                  Buffer.add_char cooked decoded;
                  st.pos <- st.pos + 2;
                  ansi ())
          | Some c ->
              Buffer.add_char cooked c;
              st.pos <- st.pos + 1;
              ansi ()
        in
        ansi ();
        go ()
    | Some '$' when peek_at st 1 = Some '(' ->
        read_dollar_paren st ~depth cooked nested;
        go ()
    | Some '$' when peek_at st 1 = Some '{' ->
        read_dollar_brace st ~depth cooked nested;
        go ()
    | Some '`' ->
        read_backtick st ~depth cooked nested;
        go ()
    | Some c ->
        Buffer.add_char cooked c;
        st.pos <- st.pos + 1;
        go ()
  in
  go ();
  let raw = String.sub st.input start (st.pos - start) in
  (Buffer.contents cooked, raw, !nested)

and read_dollar_paren st ~depth cooked nested =
  (* at '$', next '(' ; arithmetic $((...)) has no command resource of
     its own but may contain substitutions *)
  let arithmetic = peek_at st 2 = Some '(' in
  let open_pos = st.pos + 2 in
  let close = find_close_paren st open_pos in
  let inner = String.sub st.input open_pos (close - open_pos) in
  if arithmetic then begin
    let sub = { input = inner; n = String.length inner; pos = 0; commands = []; heredocs = [] } in
    extract_substitutions sub inner;
    nested := !nested @ List.rev sub.commands
  end
  else nested := !nested @ scan_nested st ~depth inner;
  Buffer.add_substring cooked st.input st.pos (close + 1 - st.pos);
  st.pos <- close + 1

and read_dollar_brace st ~depth:_ cooked nested =
  let open_pos = st.pos + 2 in
  let close = find_close_brace st open_pos in
  let inner = String.sub st.input open_pos (close - open_pos) in
  let sub = { input = inner; n = String.length inner; pos = 0; commands = []; heredocs = [] } in
  extract_substitutions sub inner;
  nested := !nested @ List.rev sub.commands;
  Buffer.add_substring cooked st.input st.pos (close + 1 - st.pos);
  st.pos <- close + 1

and read_backtick st ~depth cooked nested =
  match String.index_from_opt st.input (st.pos + 1) '`' with
  | None -> opaque "unterminated-quote"
  | Some close ->
      let inner = String.sub st.input (st.pos + 1) (close - st.pos - 1) in
      nested := !nested @ scan_nested st ~depth inner;
      Buffer.add_substring cooked st.input st.pos (close + 1 - st.pos);
      st.pos <- close + 1

(* Redirect operators, longest first (scan.ts BASH_REDIRECTS). *)
and redirect_op st =
  let ops =
    [ "&>>"; "&>"; "<<<"; "<<-"; "<<"; "<>"; "<&"; ">&"; ">|"; ">>"; ">"; "<" ]
  in
  List.find_opt (starts_with st) ops

(* One simple command: words and redirects until a list operator,
   separator, or a stop word. Returns nested commands in order. *)
and scan_simple st ~depth ~stop =
  let start = st.pos in
  let words = ref [] in
  let raw_words = ref [] in
  let nested = ref [] in
  let has_redirect = ref false in
  let has_file_redirect = ref false in
  let redirect_word_count = ref None in
  let redirect_prefix_end = ref None in
  let command_index = ref (-1) in
  let assignment_prefix = ref true in
  let end_pos = ref st.pos in
  let is_assignment raw =
    let n = String.length raw in
    let i = ref 0 in
    if n > 0 && is_name_start raw.[0] then begin
      while !i < n && is_name_char raw.[!i] do
        incr i
      done;
      if !i < n && raw.[!i] = '+' then incr i;
      !i < n && raw.[!i] = '='
    end
    else false
  in
  let rec loop () =
    skip_blanks st;
    match peek st with
    | None | Some ('\n' | ';' | ')' | '}') -> ()
    | Some '#' ->
        skip_comment st;
        loop ()
    | Some '|' -> ()
    | Some '&' when peek_at st 1 = Some '&' -> ()
    | Some '&' when peek_at st 1 = Some '>' ->
        (* &> / &>> redirect *)
        read_redirect st ~depth ~words:!words ~nested ~has_redirect
          ~has_file_redirect ~redirect_word_count ~redirect_prefix_end
          ~start;
        end_pos := st.pos;
        loop ()
    | Some '&' -> ()
    | Some ('<' | '>') when peek_at st 1 = Some '(' ->
        read_word_into st ~depth ~words ~raw_words ~nested ~command_index
          ~assignment_prefix ~is_assignment;
        end_pos := st.pos;
        loop ()
    | Some ('<' | '>') ->
        read_redirect st ~depth ~words:!words ~nested ~has_redirect
          ~has_file_redirect ~redirect_word_count ~redirect_prefix_end
          ~start;
        end_pos := st.pos;
        loop ()
    | Some c when c >= '0' && c <= '9' ->
        (* fd redirect like 2>file or 2>&1 *)
        let save = st.pos in
        while match peek st with Some d when d >= '0' && d <= '9' -> true | _ -> false do
          st.pos <- st.pos + 1
        done;
        (match peek st with
         | Some ('<' | '>') ->
             st.pos <- save;
             (* consume fd digits then redirect *)
             while match peek st with Some d when d >= '0' && d <= '9' -> true | _ -> false do
               st.pos <- st.pos + 1
             done;
             read_redirect st ~depth ~words:!words ~nested ~has_redirect
               ~has_file_redirect ~redirect_word_count ~redirect_prefix_end
               ~start;
             end_pos := st.pos;
             loop ()
         | _ ->
             st.pos <- save;
             read_word_into st ~depth ~words ~raw_words ~nested
               ~command_index ~assignment_prefix ~is_assignment;
             end_pos := st.pos;
             loop ())
    | Some _ ->
        (* stop words end the command (then/do/fi/...) at head position *)
        let save = st.pos in
        let cooked, raw, nest = read_word st ~depth in
        if !words = [] && List.mem cooked stop then begin
          st.pos <- save;
          nested := !nested @ nest
        end
        else begin
          nested := !nested @ nest;
          if !assignment_prefix && is_assignment raw then begin
            words := !words @ [ cooked ];
            raw_words := !raw_words @ [ raw ]
          end
          else begin
            if !command_index < 0 then
              command_index := List.length !words;
            assignment_prefix := false;
            words := !words @ [ cooked ];
            raw_words := !raw_words @ [ raw ]
          end;
          end_pos := st.pos;
          loop ()
        end
  in
  loop ();
  let resource =
    trim (String.sub st.input start (!end_pos - start))
  in
  let words = !words and raw_words = !raw_words in
  let owner =
    if !command_index >= 0 then begin
      let declaration =
        !command_index = 0 && not !has_redirect
        && List.mem (List.hd raw_words) declarations
      in
      Some
        {
          resource;
          words = drop !command_index words;
          raw_words = drop !command_index raw_words;
          declaration;
          redirect_word_count =
            (match !redirect_word_count with
             | Some c when c - !command_index > 0 && c < List.length words ->
                 Some (c - !command_index)
             | _ -> None);
          redirect_prefix_end = None;
        }
    end
    else if !has_file_redirect || !has_redirect then begin
      if resource = "" then None
      else
        let prefix_end =
          match !redirect_prefix_end with
          | Some e -> max 1 (min (String.length resource) e)
          | None -> String.length resource
        in
        let token = String.sub resource 0 prefix_end in
        Some
          {
            resource;
            words = [ token ];
            raw_words = [ token ];
            declaration = false;
            redirect_word_count = None;
            redirect_prefix_end = Some prefix_end;
          }
    end
    else None
  in
  (owner, !nested, words, raw_words)

and drop n list =
  let rec go n = function
    | [] -> []
    | _ :: rest when n > 0 -> go (n - 1) rest
    | l -> l
  in
  go n list

and read_word_into st ~depth ~words ~raw_words ~nested ~command_index
    ~assignment_prefix ~is_assignment =
  let cooked, raw, nest = read_word st ~depth in
  nested := !nested @ nest;
  if !assignment_prefix && is_assignment raw then begin
    words := !words @ [ cooked ];
    raw_words := !raw_words @ [ raw ]
  end
  else begin
    if !command_index < 0 then command_index := List.length !words;
    assignment_prefix := false;
    words := !words @ [ cooked ];
    raw_words := !raw_words @ [ raw ]
  end

and read_redirect st ~depth ~words ~nested ~has_redirect ~has_file_redirect
    ~redirect_word_count ~redirect_prefix_end ~start =
  (match !redirect_word_count with
   | None -> redirect_word_count := Some (List.length words)
   | Some _ -> ());
  let op =
    match redirect_op st with
    | Some op -> op
    | None -> opaque "invalid-redirect"
  in
  let op_end = st.pos + String.length op in
  st.pos <- op_end;
  has_redirect := true;
  skip_blanks st;
  match peek st with
  | None | Some ('\n' | ';' | '|' | '&' | ')' | '}') ->
      opaque "invalid-redirect"
  | Some _ ->
      let _cooked, raw, nest = read_word st ~depth in
      nested := !nested @ nest;
      let dup = op = "<&" || op = ">&" in
      let numeric_target =
        let s = raw in
        s = "-"
        ||
        let t =
          if String.length s > 0 && s.[String.length s - 1] = '-' then
            String.sub s 0 (String.length s - 1)
          else s
        in
        t <> ""
        && String.for_all (fun c -> c >= '0' && c <= '9') t
      in
      if not (dup && numeric_target) then has_file_redirect := true;
      (match !redirect_prefix_end with
       | None -> redirect_prefix_end := Some (op_end - start)
       | Some _ -> ());
      if op = "<<" || op = "<<-" then begin
        let delimiter = trim (String.map (fun c -> if c = '\'' || c = '"' then '\000' else c) raw) in
        let delimiter =
          String.concat "" (String.split_on_char '\000' delimiter)
        in
        if delimiter = "" then opaque "invalid-redirect";
        let quoted = String.contains raw '\'' || String.contains raw '"' in
        st.heredocs <- st.heredocs @ [ (delimiter, quoted) ]
      end

(* Compound constructs and lists. [stop] words terminate the list
   (then/else/fi/do/done/esac/}). *)
and scan_list st ~depth ~stop =
  let rec go () =
    skip_separators st;
    skip_blanks st;
    match peek st with
    | None | Some ')' | Some '}' -> ()
    | Some _ ->
        if starts_with st ";;" || starts_with st ";&" || starts_with st ";|" then ()
        else if at_stop_word st stop then ()
        else begin
          scan_statement st ~depth ~stop;
          (* list operators *)
          skip_blanks st;
          (match peek st with
           | Some '|' ->
               st.pos <- st.pos + if peek_at st 1 = Some '|' || peek_at st 1 = Some '&' then 2 else 1;
               skip_separators st;
               go ()
           | Some '&' when peek_at st 1 = Some '&' ->
               st.pos <- st.pos + 2;
               skip_separators st;
               go ()
           | Some (';' | '\n' | '&') -> go ()
           | _ -> go ())
        end
  in
  go ()

and at_stop_word st stop =
  let save = st.pos in
  match peek st with
  | Some c when is_name_start c ->
      let i = ref st.pos in
      while !i < st.n && is_name_char st.input.[!i] do
        incr i
      done;
      let word = String.sub st.input save (!i - save) in
      List.mem word stop
      &&
      (match if !i < st.n then Some st.input.[!i] else None with
       | None -> true
       | Some c -> is_blank c || c = '\n' || c = ';' || c = ')' || c = '}')
  | _ -> false

and expect_word st word =
  skip_separators st;
  skip_blanks st;
  if at_stop_word st [ word ] then st.pos <- st.pos + String.length word
  else opaque "compound-command"

and scan_statement st ~depth ~stop =
  skip_blanks st;
  (* negation / precommands that wrap a compound *)
  if peek st = Some '!' && (match peek_at st 1 with Some c -> is_blank c | None -> false) then begin
    st.pos <- st.pos + 1;
    scan_statement st ~depth ~stop
  end
  else if starts_with st "((" then begin
    (* arithmetic statement: resource is the whole ((...)) *)
    let start = st.pos in
    let close = find_close_paren st (st.pos + 2) in
    (* close is the second ')' of '))' when balanced *)
    let end_pos = min st.n (close + 2) in
    let resource = trim (String.sub st.input start (end_pos - start)) in
    let inner = String.sub st.input (start + 2) (max 0 (close - start - 3)) in
    let sub = { input = inner; n = String.length inner; pos = 0; commands = []; heredocs = [] } in
    extract_substitutions sub inner;
    st.pos <- end_pos;
    (* trailing redirects belong to the resource *)
    let nested = ref (List.rev sub.commands) in
    let has_redirect = ref false in
    let has_file = ref false in
    let rwc = ref None in
    let rpe = ref None in
    let rec redirects () =
      skip_blanks st;
      match peek st with
      | Some ('<' | '>') ->
          read_redirect st ~depth ~words:[ resource ] ~nested ~has_redirect
            ~has_file_redirect:has_file ~redirect_word_count:rwc
            ~redirect_prefix_end:rpe ~start;
          redirects ()
      | _ -> ()
    in
    redirects ();
    let resource =
      trim (String.sub st.input start (st.pos - start))
    in
    st.commands <-
      {
        resource;
        words = [ resource ];
        raw_words = [ resource ];
        declaration = false;
        redirect_word_count = None;
        redirect_prefix_end = None;
      }
      :: st.commands;
    st.commands <- List.rev_append !nested st.commands
  end
  else if starts_with st "[[" then begin
    (* conditional: nested substitutions are resources; the [[ ]]
       itself is not a command *)
    let start = st.pos in
    let rec find i =
      if i + 1 >= st.n then opaque "compound-command"
      else if st.input.[i] = ']' && st.input.[i + 1] = ']' then i
      else find (i + 1)
    in
    let close = find (start + 2) in
    let inner = String.sub st.input (start + 2) (close - start - 2) in
    let sub = { input = inner; n = String.length inner; pos = 0; commands = []; heredocs = [] } in
    extract_substitutions sub inner;
    (* process substitutions <(...) inside [[ ]] *)
    extract_process_substitutions sub inner;
    st.pos <- close + 2;
    st.commands <- List.rev_append (List.rev sub.commands) st.commands
  end
  else if peek st = Some '(' then begin
    st.pos <- st.pos + 1;
    scan_list st ~depth ~stop:[];
    skip_separators st;
    if peek st <> Some ')' then opaque "compound-command";
    st.pos <- st.pos + 1;
    scan_trailing_redirects st ~depth
  end
  else if peek st = Some '{' && (match peek_at st 1 with Some c -> is_blank c || c = '\n' | None -> false) then begin
    st.pos <- st.pos + 1;
    scan_list st ~depth ~stop:[ "}" ];
    skip_separators st;
    if peek st <> Some '}' then opaque "compound-command";
    st.pos <- st.pos + 1;
    scan_trailing_redirects st ~depth
  end
  else if at_stop_word st [ "if" ] then begin
    st.pos <- st.pos + 2;
    scan_list st ~depth ~stop:[ "then" ];
    expect_word st "then";
    scan_list st ~depth ~stop:[ "elif"; "else"; "fi" ];
    let rec branches () =
      if at_stop_word st [ "elif" ] then begin
        st.pos <- st.pos + 4;
        scan_list st ~depth ~stop:[ "then" ];
        expect_word st "then";
        scan_list st ~depth ~stop:[ "elif"; "else"; "fi" ];
        branches ()
      end
      else if at_stop_word st [ "else" ] then begin
        st.pos <- st.pos + 4;
        scan_list st ~depth ~stop:[ "fi" ]
      end
    in
    branches ();
    expect_word st "fi";
    scan_trailing_redirects st ~depth
  end
  else if at_stop_word st [ "while"; "until" ] then begin
    st.pos <- st.pos + (if starts_with st "while" then 5 else 5);
    scan_list st ~depth ~stop:[ "do" ];
    expect_word st "do";
    scan_list st ~depth ~stop:[ "done" ];
    expect_word st "done";
    scan_trailing_redirects st ~depth
  end
  else if at_stop_word st [ "for"; "select" ] then begin
    let kw = if starts_with st "for" then 3 else 6 in
    st.pos <- st.pos + kw;
    (* header until do/{ ; substitutions in header are resources *)
    scan_header st ~depth;
    if peek st = Some '{' then begin
      st.pos <- st.pos + 1;
      scan_list st ~depth ~stop:[ "}" ];
      skip_separators st;
      if peek st <> Some '}' then opaque "compound-command";
      st.pos <- st.pos + 1
    end
    else begin
      expect_word st "do";
      scan_list st ~depth ~stop:[ "done" ];
      expect_word st "done"
    end;
    scan_trailing_redirects st ~depth
  end
  else if at_stop_word st [ "case" ] then begin
    st.pos <- st.pos + 4;
    scan_header ~case_header:true st ~depth;
    (* patterns and bodies until esac *)
    let rec arms () =
      skip_separators st;
      skip_blanks st;
      if at_stop_word st [ "esac" ] then st.pos <- st.pos + 4
      else if st.pos >= st.n then opaque "compound-command"
      else begin
        (* pattern up to ')' *)
        let rec pattern () =
          match peek st with
          | None -> opaque "compound-command"
          | Some ')' -> st.pos <- st.pos + 1
          | Some _ ->
              let _ = read_word st ~depth in
              skip_blanks st;
              if peek st = Some '|' then begin
                st.pos <- st.pos + 1;
                pattern ()
              end
              else pattern ()
        in
        if peek st = Some '(' then st.pos <- st.pos + 1;
        pattern ();
        scan_list st ~depth ~stop:[ "esac" ];
        (* ;; ;& ;;& terminators *)
        skip_blanks st;
        if starts_with st ";;&" then st.pos <- st.pos + 3
        else if starts_with st ";;" || starts_with st ";&" || starts_with st ";|" then
          st.pos <- st.pos + 2;
        arms ()
      end
    in
    arms ();
    scan_trailing_redirects st ~depth
  end
  else if at_stop_word st [ "function" ] then begin
    st.pos <- st.pos + 8;
    skip_blanks st;
    let _name, _raw, _ = read_word st ~depth in
    skip_blanks st;
    if starts_with st "()" then st.pos <- st.pos + 2;
    skip_separators st;
    scan_statement st ~depth ~stop
  end
  else begin
    (* function definition name() body, or simple command *)
    let save = st.pos in
    let is_function =
      match peek st with
      | Some c when is_name_start c ->
          let i = ref st.pos in
          while !i < st.n && (is_name_char st.input.[!i] || st.input.[!i] = '.' || st.input.[!i] = '-' || st.input.[!i] = '+' || st.input.[!i] = ':' || st.input.[!i] = '@' || st.input.[!i] = '%') do
            incr i
          done;
          let j = ref !i in
          while !j < st.n && is_blank st.input.[!j] do
            incr j
          done;
          !j + 1 < st.n && st.input.[!j] = '(' && st.input.[!j + 1] = ')'
      | _ -> false
    in
    if is_function then begin
      let _name, _raw, _ = read_word st ~depth in
      skip_blanks st;
      st.pos <- st.pos + 2;
      skip_separators st;
      scan_statement st ~depth ~stop
    end
    else begin
      st.pos <- save;
      let owner, nested, words, _raw = scan_simple st ~depth ~stop in
      check_dynamic st words;
      (match owner with
       | Some command -> st.commands <- command :: st.commands
       | None -> ());
      st.commands <- List.rev_append nested st.commands;
      (* heredoc bodies start after the newline; the owning command's
         resource includes them (handled by extending resource) *)
      if st.heredocs <> [] then begin
        let before = st.pos in
        skip_blanks st;
        if peek st = Some '\n' then begin
          st.pos <- st.pos + 1;
          consume_heredocs st;
          (match owner with
           | Some command ->
               let resource =
                 trim (String.sub st.input save (st.pos - save))
               in
               let resource =
                 (* drop trailing newline *)
                 if resource <> "" && resource.[String.length resource - 1] = '\n'
                 then String.sub resource 0 (String.length resource - 1)
                 else resource
               in
               st.commands <-
                 List.map
                   (fun c -> if c == command then { c with resource } else c)
                   st.commands
           | None -> ());
          ignore before
        end
      end
    end
  end

and extract_process_substitutions st text =
  let n = String.length text in
  let i = ref 0 in
  while !i + 1 < n do
    if (text.[!i] = '<' || text.[!i] = '>') && text.[!i + 1] = '(' then begin
      let sub = { input = text; n; pos = !i + 2; commands = []; heredocs = [] } in
      let close = find_close_paren sub (!i + 2) in
      let inner = String.sub text (!i + 2) (close - (!i + 2)) in
      let nested = scan_nested st ~depth:0 inner in
      st.commands <- List.rev_append nested st.commands;
      i := close + 1
    end
    else incr i
  done

and scan_trailing_redirects st ~depth =
  let nested = ref [] in
  let has_redirect = ref false in
  let has_file = ref false in
  let rwc = ref None in
  let rpe = ref None in
  let start = st.pos in
  let rec go () =
    skip_blanks st;
    match peek st with
    | Some ('<' | '>') when peek_at st 1 <> Some '(' ->
        read_redirect st ~depth ~words:[] ~nested ~has_redirect
          ~has_file_redirect:has_file ~redirect_word_count:rwc
          ~redirect_prefix_end:rpe ~start;
        go ()
    | Some '&' when peek_at st 1 = Some '>' ->
        read_redirect st ~depth ~words:[] ~nested ~has_redirect
          ~has_file_redirect:has_file ~redirect_word_count:rwc
          ~redirect_prefix_end:rpe ~start;
        go ()
    | _ -> ()
  in
  go ();
  st.commands <- List.rev_append !nested st.commands

(* Header words (for/case): consume until do/in/{ at top level,
   extracting substitutions. *)
and scan_header ?(case_header = false) st ~depth =
  let rec go () =
    skip_blanks st;
    match peek st with
    | None -> opaque "compound-command"
    | Some ('\n' | ';') ->
        st.pos <- st.pos + 1;
        go ()
    | Some '{' -> ()
    | Some '(' ->
        (* zsh for value (list) / case pattern handled by caller *)
        let close = find_close_paren st (st.pos + 1) in
        let inner = String.sub st.input (st.pos + 1) (close - st.pos - 1) in
        let sub = { input = inner; n = String.length inner; pos = 0; commands = []; heredocs = [] } in
        extract_substitutions sub inner;
        st.commands <- List.rev_append (List.rev sub.commands) st.commands;
        st.pos <- close + 1;
        go ()
    | Some _ ->
        if at_stop_word st [ "do"; "in" ] then begin
          if at_stop_word st [ "in" ] then begin
            st.pos <- st.pos + 2;
            if case_header then () else begin
            (* word list until ; or newline or do *)
            let rec words () =
              skip_blanks st;
              match peek st with
              | Some ('\n' | ';') ->
                  st.pos <- st.pos + 1;
                  go ()
              | None -> opaque "compound-command"
              | Some _ ->
                  if at_stop_word st [ "do" ] then go ()
                  else begin
                    let _c, _r, nest = read_word st ~depth in
                    st.commands <- List.rev_append nest st.commands;
                    words ()
                  end
            in
            words ()
            end
          end
        end
        else begin
          let _c, _r, nest = read_word st ~depth in
          st.commands <- List.rev_append nest st.commands;
          go ()
        end
  in
  go ()

(* Dynamic execution the scanner refuses to analyze (scan.ts
   finishBashCommand): alias definitions, compgen -C/-F, set -k. *)
and check_dynamic _st words =
  let rec builtin = function
    | ("builtin" | "command" | "time" | "coproc" | "!") :: rest ->
        let rec skip_flags = function
          | w :: rest when String.length w > 0 && w.[0] = '-' -> skip_flags rest
          | l -> l
        in
        builtin (skip_flags rest)
    | l -> l
  in
  match builtin words with
  | "alias" :: args ->
      if List.exists (fun w -> String.contains w '=') args then
        opaque "dynamic-execution"
  | "compgen" :: args ->
      if
        List.exists
          (fun w ->
            String.length w > 1 && w.[0] = '-'
            && (String.contains w 'C' || String.contains w 'F'))
          args
      then opaque "dynamic-execution"
  | "set" :: args ->
      if
        List.exists
          (fun w ->
            w = "keyword"
            || (String.length w > 1 && w.[0] = '-' && String.contains w 'k'))
          args
      then opaque "dynamic-execution"
  | _ -> ()

let scan input = scan_string ~depth:0 input

(* ---------- parse: prefixes and directories (parse.ts) ---------- *)

let two_word =
  [
    "bazel"; "brew"; "bun"; "cargo"; "cdk"; "cf"; "cmake"; "composer";
    "consul"; "crictl"; "deno"; "docker"; "eksctl"; "firebase"; "flyctl";
    "git"; "go"; "gradle"; "helm"; "heroku"; "hugo"; "ip"; "kind";
    "kubectl"; "kustomize"; "make"; "mc"; "minikube"; "mongosh"; "mysql";
    "mvn"; "ng"; "npm"; "npx"; "nvm"; "nx"; "openssl"; "pip"; "pipenv";
    "pnpm"; "poetry"; "podman"; "psql"; "pulumi"; "python"; "pyenv";
    "rake"; "rbenv"; "redis-cli"; "rustup"; "serverless"; "skaffold";
    "sls"; "sst"; "swift"; "systemctl"; "terraform"; "tmux"; "turbo";
    "ufw"; "vault"; "vercel"; "volta"; "wp"; "yarn";
  ]

let three_word = [ "aws"; "az"; "doctl"; "gcloud"; "gh"; "sfdx" ]

let three_pair =
  [
    "bun run"; "bun x"; "cargo add"; "cargo run"; "consul kv"; "deno task";
    "docker builder"; "docker compose"; "docker container"; "docker image";
    "docker network"; "docker volume"; "eksctl create"; "git config";
    "git remote"; "git stash"; "ip addr"; "ip link"; "ip netns";
    "ip route"; "kind create"; "kubectl kustomize"; "kubectl rollout";
    "mc admin"; "npm exec"; "npm init"; "npm run"; "npm view";
    "openssl req"; "openssl x509"; "pnpm dlx"; "pnpm exec"; "pnpm run";
    "podman container"; "podman image"; "pulumi stack";
    "terraform workspace"; "vault auth"; "vault kv"; "yarn dlx"; "yarn run";
  ]

let take n list =
  let rec go n acc = function
    | [] -> List.rev acc
    | x :: rest -> if n <= 0 then List.rev acc else go (n - 1) (x :: acc) rest
  in
  go n [] list

let prefix tokens =
  match tokens with
  | [] -> []
  | head :: _ ->
      if
        List.length tokens > 1
        && List.mem (head ^ " " ^ List.nth tokens 1) three_pair
      then take 3 tokens
      else if List.mem head three_word then take 3 tokens
      else if List.mem head two_word then take 2 tokens
      else take 1 tokens

(* isStaticBashWord (parse.ts): a word whose value is known without
   running the shell. Dynamic words collapse to "$" for directory
   purposes and stay unresolved. *)
let is_static_word raw =
  let n = String.length raw in
  let quote = ref None in
  let braces = ref [] in
  let segment_started = ref false in
  let segment_leading_dot = ref false in
  let segment_glob = ref false in
  let has_ansi_escape = ref false in
  let has_unquoted_glob = ref false in
  let record char unquoted_glob =
    if unquoted_glob then has_unquoted_glob := true;
    if !has_ansi_escape && !has_unquoted_glob then false
    else if char = '/' then begin
      segment_started := false;
      segment_leading_dot := false;
      segment_glob := false;
      true
    end
    else begin
      if not !segment_started then begin
        segment_started := true;
        segment_leading_dot := char = '.'
      end;
      if unquoted_glob then segment_glob := true;
      not (!segment_leading_dot && !segment_glob)
    end
  in
  let expansion_at i =
    (* $ followed by expansion start *)
    i + 1 < n
    &&
    let next = raw.[i + 1] in
    is_name_char next
    || List.mem next [ '@'; '*'; '#'; '?'; '$'; '!'; '('; '{'; '['; '-' ]
  in
  let rec go i =
    if i >= n then !quote = None
    else
      let c = raw.[i] in
      let next = if i + 1 < n then raw.[i + 1] else '\000' in
      match !quote with
      | Some '\'' ->
          if c = '\'' then begin
            quote := None;
            go (i + 1)
          end
          else record c false && go (i + 1)
      | Some '$' ->
          (* $'...' *)
          if c = '\\' then begin
            has_ansi_escape := true;
            if !has_unquoted_glob then false else go (i + 2)
          end
          else if c = '\'' then begin
            quote := None;
            go (i + 1)
          end
          else record c false && go (i + 1)
      | Some '"' ->
          if c = '\\' && List.mem next [ '$'; '`'; '"'; '\\'; '\n' ] then
            (next = '\n' || record next false) && go (i + 2)
          else if c = '"' then begin
            quote := None;
            go (i + 1)
          end
          else if c = '`' || (c = '$' && expansion_at i) then false
          else record c false && go (i + 1)
      | _ ->
          if c = '\\' then (next = '\n' || record next false) && go (i + 2)
          else if c = '\'' then begin
            quote := Some '\'';
            go (i + 1)
          end
          else if c = '"' then begin
            quote := Some '"';
            go (i + 1)
          end
          else if c = '$' && next = '\'' then begin
            quote := Some '$';
            go (i + 2)
          end
          else if c = '$' && next = '"' then begin
            quote := Some '"';
            go (i + 2)
          end
          else if
            c = '`'
            || ((c = '<' || c = '>' || c = '=') && next = '(')
            || (c = '$' && expansion_at i)
          then false
          else if c = '{' then begin
            braces := false :: !braces;
            record c false && go (i + 1)
          end
          else if c = '}' && !braces <> [] then begin
            let expanded = List.hd !braces in
            braces := List.tl !braces;
            if expanded then false else record c false && go (i + 1)
          end
          else begin
            (if !braces <> [] && (c = ',' || (c = '.' && next = '.')) then
               braces := true :: List.tl !braces);
            record c (c = '*' || c = '?' || c = '[') && go (i + 1)
          end
  in
  go 0

let passwd_homes () =
  try
    let ic = open_in "/etc/passwd" in
    let homes = ref [] in
    (try
       while true do
         let line = input_line ic in
         match String.split_on_char ':' line with
         | name :: _ :: _ :: _ :: _ :: home :: _ when name <> "" && home <> "" ->
             homes := (name, home) :: !homes
         | _ -> ()
       done
     with End_of_file -> ());
    close_in ic;
    !homes
  with Sys_error _ -> []

let normalize_path path =
  let absolute = String.length path > 0 && path.[0] = '/' in
  let rec go acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  let joined = String.concat "/" (go [] (String.split_on_char '/' path)) in
  if absolute then "/" ^ joined else if joined = "" then "." else joined

let expand_known_directory ~cwd ~home ~unquoted_tilde value =
  if String.contains value '$' || String.contains value '`' then None
  else
    let resolved =
      String.map (fun c -> if c = '\000' then '$' else c) value
    in
    if String.length resolved > 0 && resolved.[0] = '~' then begin
      match home with
      | None -> Some (if unquoted_tilde then resolved else "./" ^ resolved)
      | Some home ->
          if resolved = "~" then Some home
          else if String.length resolved > 1 && resolved.[1] = '/' then
            Some (normalize_path (home ^ String.sub resolved 1 (String.length resolved - 1)))
          else if unquoted_tilde then begin
            if resolved = "~+" then Some cwd
            else if
              String.length resolved > 2
              && String.sub resolved 0 3 = "~+/"
            then
              Some (normalize_path (cwd ^ String.sub resolved 2 (String.length resolved - 2)))
            else
              (* ~user, ~-, ~+1, ~0 *)
              let rest = String.sub resolved 1 (String.length resolved - 1) in
              let name_end =
                let i = ref 0 in
                while
                  !i < String.length rest
                  && (is_name_char rest.[!i] || rest.[!i] = '.' || rest.[!i] = '-')
                do
                  incr i
                done;
                !i
              in
              let name = String.sub rest 0 name_end in
              let tail =
                String.sub rest name_end (String.length rest - name_end)
              in
              if name = "" && rest <> "" && (rest.[0] = '+' || rest.[0] = '-') then None
              else if tail <> "" && tail.[0] <> '/' then Some resolved
              else if
                name = "" || name = "-" || name = "+"
                || String.for_all (fun c -> c >= '0' && c <= '9') name
                || (String.length name > 1
                    && (name.[0] = '+' || name.[0] = '-')
                    && String.for_all
                         (fun c -> c >= '0' && c <= '9')
                         (String.sub name 1 (String.length name - 1)))
              then None
              else
                match List.assoc_opt name (passwd_homes ()) with
                | Some user_home -> Some (user_home ^ tail)
                | None -> None
          end
          else Some resolved
    end
    else Some resolved

(* Directory targets of a cd-family command. [complete] means every
   operand resolved, so the command itself needs no shell resource. *)
let directory_args ~cwd ~home parts =
  (* parts: (text, raw) list starting at the cd word *)
  match parts with
  | [] -> ([], false)
  | (head, _) :: rest ->
      let head = String.lowercase_ascii head in
      if head = "popd" || head = "pop-location" then ([], false)
      else
        let end_of_options = ref false in
        let operands =
          List.filter
            (fun (text, _raw) ->
              if !end_of_options then true
              else if text = "--" then begin
                end_of_options := true;
                false
              end
              else if text = "-" then true
              else not (String.length text > 0 && text.[0] = '-'))
            rest
        in
        if operands = [] then ([], false)
        else
          let resolved =
            List.map
              (fun (text, raw) ->
                if text = "-" then None
                else
                  let value =
                    if is_static_word raw then
                      String.map
                        (fun c -> if c = '$' then '\000' else c)
                        text
                    else "$"
                  in
                  expand_known_directory ~cwd ~home
                    ~unquoted_tilde:(String.length raw > 0 && raw.[0] = '~')
                    value)
              operands
          in
          let directories = List.filter_map (fun x -> x) resolved in
          (directories, List.length directories = List.length operands)

let unwrap_directory_command raw_words (parts : (string * string) list) =
  match raw_words with
  | head :: _ when List.mem head cwd_commands -> Some parts
  | _ ->
      let rec go index (words : string list) (parts : (string * string) list) =
        match words with
        | ("builtin" | "command") :: rest ->
            let wrapper = List.hd words in
            let rec skip_flags (words : string list) (parts : (string * string) list) =
              match words with
              | flag :: rest when String.length flag > 0 && flag.[0] = '-' ->
                  if flag = "--" then (rest, (match parts with _ :: tl -> tl | [] -> []))
                  else if
                    wrapper = "command"
                    && String.length flag > 1
                    && (String.contains flag 'v' || String.contains flag 'V')
                  then ([], [])
                  else skip_flags rest (match parts with _ :: tl -> tl | [] -> [])
              | _ -> (words, parts)
            in
            let words, parts = skip_flags rest (match parts with _ :: tl -> tl | [] -> []) in
            go (index + 1) words parts
        | head :: _ when index > 0 && List.mem head cwd_commands -> Some parts
        | _ -> None
      in
      go 0 raw_words parts

let parse ?home ~cwd command =
  match scan command with
  | Opaque reason -> Opaque_parse reason
  | Scanned scanned ->
      let commands = ref [] in
      let directories = ref [] in
      List.iter
        (fun (item : command) ->
          if item.declaration then ()
          else
            match item.redirect_prefix_end with
            | Some prefix_end ->
                let head = String.sub item.resource 0 prefix_end in
                let separator =
                  if prefix_end < String.length item.resource then
                    let next = item.resource.[prefix_end] in
                    if next = '\t' || next = '\n' then String.make 1 next
                    else " "
                  else " "
                in
                commands :=
                  { resource = item.resource; save = head ^ separator ^ "*" }
                  :: !commands
            | None ->
                let words =
                  match item.redirect_word_count with
                  | Some count -> take count item.raw_words
                  | None -> item.raw_words
                in
                let parts =
                  List.map2 (fun text raw -> (text, raw)) item.words
                    item.raw_words
                in
                let directory_command =
                  unwrap_directory_command item.raw_words parts
                in
                let complete =
                  match directory_command with
                  | Some dc ->
                      let dirs, complete =
                        directory_args ~cwd ~home dc
                      in
                      directories := !directories @ dirs;
                      dc == parts && complete
                  | None -> false
                in
                if not complete then begin
                  let selected = prefix words in
                  commands :=
                    {
                      resource = item.resource;
                      save = String.concat " " selected ^ " *";
                    }
                    :: !commands
                end)
        scanned;
      Parsed
        { commands = List.rev !commands; directories = !directories }

(* ---------- permission requests (permissions.ts) ---------- *)

type request = {
  action : string;
  resources : string list;
  save : string list option;
  reason : string option;
}

(* Lexical resolution only: a symlink operand inside the workspace
   does not become external (tool-shell numeric symlink case), while
   a continued ../outside operand does. *)
let resolve_path ~cwd path =
  if String.length path > 0 && path.[0] = '/' then normalize_path path
  else normalize_path (cwd ^ "/" ^ path)

let contains ~root path =
  root = path
  || (String.length path > String.length root
      && String.sub path 0 (String.length root) = root
      && path.[String.length root] = '/')

type requests_result =
  | Requests of request list
  | Unverifiable of string (* full message *)

let unverifiable_message reason =
  Printf.sprintf
    "Portable shell scanner cannot analyze command: %s. A shell deny rule is configured and the command cannot be checked against it; rewrite it without eval or other dynamic execution."
    reason

let requests ?home ?(once = false) ~cwd ~has_shell_deny command =
  match parse ?home ~cwd command with
  | Opaque_parse reason ->
      if has_shell_deny then Unverifiable (unverifiable_message reason)
      else
        Requests
          [
            {
              action = "external_directory";
              resources = [ "*" ];
              save = None;
              reason = None;
            };
            {
              action = "shell";
              resources = [ command ];
              save = None;
              reason = Some reason;
            };
          ]
  | Parsed parsed ->
      let root = normalize_path cwd in
      let external_resources =
        parsed.directories
        |> List.map (resolve_path ~cwd)
        |> List.filter (fun dir -> not (contains ~root dir))
        |> List.map (fun dir -> dir ^ "/*")
        |> List.sort_uniq String.compare
      in
      let external_req =
        if external_resources = [] then []
        else
          [
            {
              action = "external_directory";
              resources = external_resources;
              save = (if once then None else Some [ "*" ]);
              reason = None;
            };
          ]
      in
      let shell =
        if parsed.commands = [] && not once then []
        else
          [
            {
              action = "shell";
              resources =
                (if parsed.commands = [] then [ command ]
                 else List.map (fun (c : parsed_command) -> c.resource) parsed.commands);
              save =
                (if once then None
                 else Some (List.map (fun (c : parsed_command) -> c.save) parsed.commands));
              reason = None;
            };
          ]
      in
      Requests (external_req @ shell)
