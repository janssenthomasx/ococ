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

   POSIX/bash/zsh plus PowerShell (scanPowerShell) below. *)

type command = {
  resource : string;
  words : string list;
  raw_words : string list;
  declaration : bool;
  word_ends : int list;
  statement_head : bool;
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
          word_ends = [];
          statement_head = false;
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
            word_ends = [];
            statement_head = false;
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
        word_ends = [];
        statement_head = false;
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

(* ---------- PowerShell scanner (scan.ts scanPowerShell) ---------- *)

type ps_clause =
  | Ps_member
  | Ps_block
  | Ps_if
  | Ps_try
  | Ps_clause
  | Ps_switch
  | Ps_paren
  | Ps_do

type ps_hash = Ps_hash_no | Ps_hash_yes | Ps_hash_clause | Ps_hash_switch

exception Ps_opaque of string
exception Ps_continue
exception Ps_break

let ps_opaque reason = raise (Ps_opaque reason)

let ps_is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\011' || c = '\012'

let ps_is_letter c =
  (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || Char.code c >= 0x80

let ps_is_digit c = c >= '0' && c <= '9'
let ps_is_word c = ps_is_letter c || ps_is_digit c || c = '_'
let ps_is_name c = ps_is_word c
let ps_is_name_q c = ps_is_name c || c = '?'

let ps_at input i = if i >= 0 && i < String.length input then Some input.[i] else None

let ps_sub input start len =
  let n = String.length input in
  let start = max 0 (min n start) in
  let len = max 0 (min (n - start) len) in
  String.sub input start len

let ps_starts input i s =
  let m = String.length s in
  i + m <= String.length input && String.sub input i m = s

let ps_starts_ci input i s =
  ps_starts (String.lowercase_ascii input) i (String.lowercase_ascii s)

let ps_trim_end s =
  let j = ref (String.length s) in
  while !j > 0 && ps_is_space s.[!j - 1] do
    decr j
  done;
  String.sub s 0 !j

let ps_trim s = ps_trim_end (trim s)

let ps_ends_with s suffix =
  let n = String.length s and m = String.length suffix in
  n >= m && String.sub s (n - m) m = suffix

let ps_utf8_of_codepoint cp =
  let b = Buffer.create 4 in
  if cp < 0x80 then Buffer.add_char b (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char b (Char.chr (0xc0 lor (cp lsr 6)));
    Buffer.add_char b (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else if cp < 0x10000 then begin
    Buffer.add_char b (Char.chr (0xe0 lor (cp lsr 12)));
    Buffer.add_char b (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char b (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else begin
    Buffer.add_char b (Char.chr (0xf0 lor (cp lsr 18)));
    Buffer.add_char b (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
    Buffer.add_char b (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char b (Char.chr (0x80 lor (cp land 0x3f)))
  end;
  Buffer.contents b

(* powerShellEscape: returns (value, end_index) *)
let ps_escape input start line_continuation skipped =
  let next = ref (start + 1) in
  while Hashtbl.mem skipped !next do
    incr next
  done;
  match ps_at input !next with
  | None -> None
  | Some c when c = '\r' || c = '\n' ->
      if line_continuation && c = '\r' && ps_at input (!next + 1) = Some '\n'
      then Some ("\r\n", !next + 1)
      else Some (String.make 1 c, !next)
  | Some 'u' when ps_at input (!next + 1) = Some '{' ->
      let i = ref (!next + 2) in
      let hex = Buffer.create 6 in
      while
        !i < String.length input
        && Buffer.length hex < 6
        &&
        let c = input.[!i] in
        ps_is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
      do
        Buffer.add_char hex input.[!i];
        incr i
      done;
      if
        Buffer.length hex = 0
        || ps_at input !i <> Some '}'
      then None
      else
        let cp = int_of_string ("0x" ^ Buffer.contents hex) in
        if cp > 0x10ffff then None
        else Some (ps_utf8_of_codepoint cp, !i)
  | Some c ->
      let value =
        match c with
        | '0' -> "\000"
        | 'a' -> "\007"
        | 'b' -> "\008"
        | 'e' -> "\027"
        | 'f' -> "\012"
        | 'n' -> "\n"
        | 'r' -> "\r"
        | 't' -> "\t"
        | 'v' -> "\011"
        | other -> String.make 1 other
      in
      Some (value, !next)

let ps_braced_variable input start skipped =
  let rec go index =
    if index >= String.length input then None
    else if Hashtbl.mem skipped index then go (index + 1)
    else if input.[index] = '`' then
      match ps_escape input index false skipped with
      | None -> None
      | Some (_, e) -> go (e + 1)
    else if input.[index] = '}' then
      if index > start + 2 then Some index else None
    else go (index + 1)
  in
  go (start + 2)

(* powerShellSubExpression: skipped set + rawEnd *)
let ps_sub_expression input start here_string budget skipped =
  let next_skipped = Hashtbl.copy skipped in
  let depth = ref 1 in
  let raw_end = ref None in
  let index = ref start in
  let ok = ref true in
  while !ok && !index < String.length input do
    decr budget;
    if !budget < 0 then ok := false
    else if Hashtbl.mem next_skipped !index then incr index
    else begin
      let char = input.[!index] in
      if char = '(' then incr depth
      else if char = ')' then begin
        decr depth;
        if !depth = 0 && !raw_end = None then raw_end := Some !index
      end
      else if (not here_string) && (char = '"' || char = '`') then begin
        let next = ref (!index + 1) in
        while Hashtbl.mem next_skipped !next do
          incr next
        done;
        if ps_at input !next = Some '"' then begin
          Hashtbl.replace next_skipped !index ();
          index := !next
        end
      end;
      incr index
    end
  done;
  if not !ok then None else Some (next_skipped, !raw_end)

let ps_stop_parsing_end input start skipped =
  let quoted = ref false in
  let rec go index =
    if index >= String.length input then String.length input
    else if Hashtbl.mem skipped index then go (index + 1)
    else begin
      if input.[index] = '"' then quoted := not !quoted;
      if
        input.[index] = '\r' || input.[index] = '\n'
        || ((input.[index] = '|'
             || (input.[index] = '&' && ps_at input (index + 1) = Some '&'))
            && not !quoted)
      then index
      else go (index + 1)
    end
  in
  go start

(* powerShellRedirect: Some redirect | None not-a-redirect | raise via
   [Invalid] marker *)
let ps_redirect input index =
  let cursor = ref index in
  if ps_at input !cursor = Some '*' then incr cursor
  else
    while
      match ps_at input !cursor with Some c -> ps_is_digit c | None -> false
    do
      incr cursor
    done;
  if ps_at input !cursor <> Some '>' then `None
  else begin
    incr cursor;
    if ps_at input !cursor = Some '>' then incr cursor;
    if ps_at input !cursor = Some '&' then begin
      incr cursor;
      while
        match ps_at input !cursor with Some c -> ps_is_digit c | None -> false
      do
        incr cursor
      done
    end;
    let redirect = ps_sub input index (!cursor - index) in
    (* redirect shape check *)
    let valid =
      let n = String.length redirect in
      let stream_ok c = (c >= '1' && c <= '6') || c = '*' in
      if n >= 1 && redirect.[n - 1] = '>' then
        let body = ps_trim_end redirect in
        ignore body;
        (n = 1)
        || (n = 2 && (redirect = ">>" || stream_ok redirect.[0]))
        || (n = 3 && stream_ok redirect.[0] && redirect.[1] = '>')
      else
        n = 4
        && ((redirect.[0] >= '2' && redirect.[0] <= '6') || redirect.[0] = '*')
        && String.sub redirect 1 3 = ">&1"
    in
    if valid then `Some redirect else `Invalid
  end

(* regex helpers *)
let ps_boundary_after input i =
  match ps_at input i with
  | None -> true
  | Some c ->
      ps_is_space c || List.mem c [ '&'; '('; ')'; ','; ';'; '{'; '|'; '}' ]

let ps_keyword_at input index =
  let i = ref index in
  while
    match ps_at input !i with
    | Some c -> (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    | None -> false
  do
    incr i
  done;
  if !i = index || not (ps_boundary_after input !i) then None
  else Some (String.lowercase_ascii (ps_sub input index (!i - index)))

let ps_word_paren_at input index word =
  if not (ps_starts_ci input index word) then false
  else
    let i = ref (index + String.length word) in
    while match ps_at input !i with Some c -> ps_is_space c | None -> false do
      incr i
    done;
    ps_at input !i = Some '('

let ps_label_at input index =
  if ps_at input index <> Some ':' then None
  else
    match ps_at input (index + 1) with
    | Some c when ps_is_letter c && Char.code c < 0x80 || c = '_' ->
        let i = ref (index + 2) in
        while
          match ps_at input !i with
          | Some c -> ps_is_word c && Char.code c < 0x80
          | None -> false
        do
          incr i
        done;
        let j = ref !i in
        while match ps_at input !j with Some c -> ps_is_space c | None -> false do
          incr j
        done;
        let kws = [ "while"; "foreach"; "for"; "do"; "switch" ] in
        if
          List.exists
            (fun kw ->
              ps_starts_ci input !j kw
              && ps_boundary_after input (!j + String.length kw))
            kws
        then Some (!i - index)
        else None
    | _ -> None

let ps_parameter_colon raw =
  let n = String.length raw in
  n >= 3 && raw.[0] = '-' && raw.[n - 1] = ':'
  && (ps_is_letter raw.[1] || raw.[1] = '_' || raw.[1] = '?')
  &&
  let rec go i =
    i >= n - 1 || ((ps_is_name_q raw.[i] || raw.[i] = '-') && go (i + 1))
  in
  go 2

let ps_stop_parsing_at input index =
  ps_starts input index "--%"
  &&
  match ps_at input (index + 3) with
  | None -> true
  | Some c -> ps_is_space c || List.mem c [ ';'; '|'; '&'; '('; ')'; '{'; '}' ]

let ps_at_opener input index =
  match ps_at input index with
  | Some c ->
      List.mem c [ '('; '{'; '\''; '"' ] || ps_is_name_q c
  | None -> false

let ps_indexable_var_at input index =
  match ps_at input index with
  | Some ':' -> (
      match ps_at input (index + 1) with
      | Some c -> ps_is_name_q c
      | None -> false)
  | Some c -> ps_is_name c
  | None -> false

(* POWERSHELL_EXPRESSION_RE approximation, faithful alternatives *)
let ps_expression_at input index =
  let n = String.length input in
  let at i = ps_at input i in
  let scan_name i =
    let j = ref i in
    while match at !j with Some c -> ps_is_name_q c | None -> false do
      incr j
    done;
    !j
  in
  let dollar_var i =
    (* at '$' *)
    match at (i + 1) with
    | Some '{' -> true
    | Some c when c = '?' || c = '$' || c = '^' ->
        (match at (i + 2) with
         | None -> true
         | Some d ->
             ps_is_space d
             || List.mem d [ ';'; '|'; '&'; '('; ')'; '{'; '}'; ','; '#'; '>' ])
    | Some ':' -> (
        match at (i + 2) with Some c -> ps_is_name_q c | None -> false)
    | Some c when ps_is_name c ->
        let j = scan_name (i + 1) in
        if at j = Some ':' then
          match at (j + 1) with Some c -> ps_is_name_q c | None -> true
        else true
    | _ -> false
  in
  let number i =
    let j = ref i in
    let ok =
      if ps_starts_ci input i "0x" then begin
        j := i + 2;
        let s = !j in
        while
          match at !j with
          | Some c ->
              ps_is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
          | None -> false
        do
          incr j
        done;
        !j > s
      end
      else if ps_starts_ci input i "0b" then begin
        j := i + 2;
        let s = !j in
        while at !j = Some '0' || at !j = Some '1' do
          incr j
        done;
        !j > s
      end
      else begin
        let int_digits = ref 0 in
        while match at !j with Some c -> ps_is_digit c | None -> false do
          incr j;
          incr int_digits
        done;
        if at !j = Some '.' && at (!j + 1) <> Some '.' then begin
          incr j;
          while match at !j with Some c -> ps_is_digit c | None -> false do
            incr j
          done
        end;
        if !int_digits = 0 then false
        else begin
          (match at !j with
           | Some ('e' | 'E') ->
               let k = ref (!j + 1) in
               if at !k = Some '+' || at !k = Some '-' then incr k;
               let s = !k in
               while match at !k with Some c -> ps_is_digit c | None -> false do
                 incr k
               done;
               if !k > s then j := !k
           | _ -> ());
          true
        end
      end
    in
    if not ok then false
    else begin
      (* suffixes [dDlLnN]|[uU][sSyYlL]?|[sSyY] then [kKmMgGtTpP][bB] *)
      (match at !j with
       | Some c when List.mem c [ 'd'; 'D'; 'l'; 'L'; 'n'; 'N'; 's'; 'S'; 'y'; 'Y' ] ->
           incr j
       | Some ('u' | 'U') ->
           incr j;
           (match at !j with
            | Some c when List.mem c [ 's'; 'S'; 'y'; 'Y'; 'l'; 'L' ] -> incr j
            | _ -> ())
       | _ -> ());
      (match (at !j, at (!j + 1)) with
       | Some c, Some ('b' | 'B')
         when List.mem c [ 'k'; 'K'; 'm'; 'M'; 'g'; 'G'; 't'; 'T'; 'p'; 'P' ] ->
           j := !j + 2
       | _ -> ());
      match at !j with
      | None -> true
      | Some c ->
          ps_is_space c
          || List.mem c
               [ '!'; '#'; '%'; '&'; '('; ')'; '*'; '+'; ','; '-'; '/'; '.';
                 ';'; '<'; '='; '>'; ']'; '|'; '{'; '}' ]
    end
  in
  let i = ref index in
  while at !i = Some '!' do
    incr i
  done;
  let bangs = !i - index in
  if at !i = Some '$' then begin
    (* optional ++/--/[+-] before $ handled below via prefix scan *)
    dollar_var !i
  end
  else if
    (ps_starts input !i "++" || ps_starts input !i "--"
    || at !i = Some '+' || at !i = Some '-')
    && at (if ps_starts input !i "++" || ps_starts input !i "--" then !i + 2 else !i + 1)
       = Some '$'
  then
    dollar_var
      (if ps_starts input !i "++" || ps_starts input !i "--" then !i + 2
       else !i + 1)
  else if bangs > 0 then
    (* !(?![letters_.digit]) already consumed; also !*[+-]?number *)
    let j = if at !i = Some '+' || at !i = Some '-' then !i + 1 else !i in
    (match at !i with
     | Some c -> not (ps_is_letter c || c = '_' || c = '.' || ps_is_digit c)
     | None -> true)
    || number j
  else
    match at index with
    | Some '!' ->
        (match at (index + 1) with
         | Some c -> not (ps_is_letter c || c = '_' || c = '.' || ps_is_digit c)
         | None -> true)
    | Some '+' ->
        (match at (index + 1) with
         | Some c ->
             not (c = '=' || ps_is_letter c || c = '_' || c = '.' || ps_is_digit c)
         | None -> true)
        || number (index + 1)
    | Some '-' ->
        if ps_starts input index "--" then at (index + 2) <> Some '='
        else if
          List.exists
            (fun kw ->
              ps_starts_ci input (index + 1) kw
              &&
              match at (index + 1 + String.length kw) with
              | Some c -> not (ps_is_letter c)
              | None -> true)
            [ "not"; "bnot"; "join"; "split"; "isplit"; "csplit" ]
        then true
        else
          (match at (index + 1) with
           | Some c ->
               not
                 (c = '=' || ps_is_letter c || ps_is_digit c || c = '_'
                 || c = '?' || c = '.')
           | None -> true)
          || number (index + 1)
    | Some ',' ->
        (* comma not trailing *)
        let rest = ps_sub input (index + 1) (n - index - 1) in
        ps_trim rest <> ""
    | Some c when ps_is_digit c -> number index
    | Some '.' -> (
        match at (index + 1) with Some c -> ps_is_digit c && number index | None -> false)
    | _ -> false

let rec ps_scan_list input start depth budget close hash skipped =
  (* returns (commands, end_index) or raises Ps_opaque *)
  if depth >= max_depth || !budget < 0 then ps_opaque "invalid-structure";
  let commands = ref [] in
  let nested = ref [] in
  let words = ref [] in
  let raw_words = ref [] in
  let word_ends = ref [] in
  let initial_expression = hash = Ps_hash_yes || hash = Ps_hash_clause in
  let initial_clause =
    if hash = Ps_hash_clause || hash = Ps_hash_switch then Some Ps_member
    else None
  in
  let segment = ref start in
  let word = ref "" in
  let started = ref false in
  let word_start = ref start in
  let quote = ref None in
  let standalone = ref false in
  let expression = ref initial_expression in
  let clause = ref initial_clause in
  let after = ref None in
  (* "do" | "if" | "try" *)
  let indexable = ref `No in
  (* `No | `Variable | `Closed | `Member *)
  let member_chain_start = ref None in
  let has_member_access = ref false in
  let has_file_redirect = ref false in
  let stop_parsing = ref false in
  let command_end = ref start in
  let statement_head = ref true in
  let invalid = ref false in
  let redirect_target = ref false in
  let dangling = ref false in
  let invocation = ref false in
  let index = ref start in
  let previous_word () =
    if !started then !word
    else match List.rev !words with last :: _ -> last | [] -> ""
  in
  let after_member_operator () =
    !indexable = `Member
    &&
    let prev = previous_word () in
    ps_ends_with prev "." || ps_ends_with prev ":"
  in
  let reset_member () =
    indexable := `No;
    member_chain_start := None;
    has_member_access := false
  in
  let finish_word end_ =
    if !started then begin
      if
        !word = "--%" && !words <> [] && not !expression && !clause = None
        && not !redirect_target
        && (match ps_at input !word_start with
            | Some c -> c <> '\'' && c <> '"'
            | None -> true)
        && not
             (match List.rev !raw_words with
              | last :: _ -> ps_ends_with last ","
              | [] -> false)
        && not
             (ps_parameter_colon
                (match List.rev !raw_words with last :: _ -> last | [] -> ""))
      then stop_parsing := true;
      if not !redirect_target then begin
        if !words = [] && not !invocation then segment := !word_start;
        words := !words @ [ !word ];
        raw_words := !raw_words @ [ ps_sub input !word_start (end_ - !word_start) ];
        word_ends := !word_ends @ [ end_ ];
        dangling := false
      end;
      command_end := end_;
      redirect_target := false;
      word := "";
      started := false
    end
  in
  let finish_command ?(required = false) end_ =
    finish_word end_;
    if !words <> [] && ((not !expression && !clause = None) || !has_file_redirect)
    then
      commands :=
        !commands
        @ [
            {
              resource =
                ps_trim_end (ps_sub input !segment (!command_end - !segment));
              words = !words;
              raw_words = !raw_words;
              declaration = false;
              word_ends = List.map (fun v -> v - !segment) !word_ends;
              statement_head =
                !statement_head && not !invocation && not !expression
                && !clause = None;
              redirect_word_count = None;
              redirect_prefix_end = None;
            };
          ]
    else if
      ((not !expression) && !clause = None && !invocation)
      || (required && !words = [] && !nested = [])
      || (match !clause with Some c -> c <> Ps_member | None -> false)
    then invalid := true;
    if !redirect_target then invalid := true;
    commands := !commands @ !nested;
    nested := [];
    words := [];
    raw_words := [];
    word_ends := [];
    redirect_target := false;
    has_file_redirect := false;
    invocation := false;
    expression := initial_expression;
    clause := initial_clause;
    after := None;
    reset_member ();
    stop_parsing := false
  in
  let n = String.length input in
  (try
     while !index < n do
       (try
          decr budget;
          if !budget < 0 then ps_opaque "invalid-structure";
          if Hashtbl.mem skipped !index then raise Ps_continue;
          let char = input.[!index] in
          let in_expression = !expression && not !redirect_target in
          let at_boundary =
            (not !started) || ((not in_expression) && ps_ends_with !word ",")
          in
          if not !started then word_start := !index;
          if !stop_parsing then begin
            let stop = ps_stop_parsing_end input !index skipped in
            let slice = ps_sub input !index (stop - !index) in
            let text = ps_trim slice in
            if text <> "" then begin
              let lead =
                let i = ref 0 in
                while !i < String.length slice && ps_is_space slice.[!i] do
                  incr i
                done;
                !i
              in
              word_start := !index + lead;
              word := text;
              started := true;
              finish_word (!word_start + String.length text)
            end;
            stop_parsing := false;
            index := stop - 1;
            raise Ps_continue
          end;
          (match !quote with
           | Some q ->
               let next_quote = ref (!index + 1) in
               while Hashtbl.mem skipped !next_quote do
                 incr next_quote
               done;
               if char = q && ps_at input !next_quote = Some q then begin
                 word := !word ^ String.make 1 q;
                 index := !next_quote
               end
               else if char = q then begin
                 quote := None;
                 if !standalone then begin
                   finish_word (!index + 1);
                   indexable := `Closed
                 end
               end
               else if q = '"' && char = '`' then begin
                 match ps_escape input !index false skipped with
                 | None -> ps_opaque "unterminated-escape"
                 | Some (value, e) ->
                     word := !word ^ value;
                     index := e
               end
               else if q = '"' && char = '$' && ps_at input (!index + 1) = Some '{'
               then begin
                 match ps_braced_variable input !index skipped with
                 | None -> ps_opaque "invalid-structure"
                 | Some e ->
                     word := !word ^ ps_sub input !index (e + 1 - !index);
                     index := e
               end
               else if q = '"' && char = '$' && ps_at input (!index + 1) = Some '('
               then begin
                 match ps_sub_expression input (!index + 2) false budget skipped with
                 | None -> ps_opaque "invalid-structure"
                 | Some (sub_skipped, raw_end) ->
                     let sub_commands, sub_end =
                       ps_scan_list input (!index + 2) (depth + 1) budget
                         (Some ')') Ps_hash_no sub_skipped
                     in
                     nested := !nested @ sub_commands;
                     let e =
                       match raw_end with
                       | Some r when r > sub_end -> r
                       | _ -> sub_end
                     in
                     word := !word ^ ps_sub input !index (e + 1 - !index);
                     index := e
               end
               else word := !word ^ String.make 1 char;
               raise Ps_continue
           | None -> ());
          if char = '\'' || char = '"' then begin
            if (not !started) && !words = [] && not !invocation then
              expression := true;
            quote := Some char;
            let dynamic_member = after_member_operator () in
            standalone :=
              at_boundary || (!expression && not !redirect_target)
              || dynamic_member;
            if dynamic_member then has_member_access := true
            else if !standalone then begin
              member_chain_start := Some !index;
              has_member_access := false
            end
            else reset_member ();
            started := true;
            raise Ps_continue
          end;
          if char = '`' then begin
            match ps_escape input !index (at_boundary || in_expression) skipped with
            | None -> ps_opaque "unterminated-escape"
            | Some (value, e) ->
                let raw_space =
                  match ps_at input (!index + 1) with
                  | Some c -> ps_is_space c
                  | None -> false
                in
                if (in_expression || at_boundary) && !started && raw_space then
                  finish_word !index
                else if (not at_boundary) || not raw_space then begin
                  started := true;
                  if
                    not
                      (!indexable = `Member
                      && String.length value > 0
                      && ps_is_name value.[0])
                  then reset_member ();
                  word := !word ^ value
                end;
                index := e;
                raise Ps_continue
            end;
          if
            (not !started) && !words <> [] && not !expression
            && !clause = None && not !redirect_target
            && ps_stop_parsing_at input !index
          then begin
            word := "--%";
            started := true;
            finish_word (!index + 3);
            index := !index + 2;
            raise Ps_continue
          end;
          if
            char = '<' && ps_at input (!index + 1) = Some '#'
            && (at_boundary || in_expression || !indexable = `Member)
          then begin
            let member_operator = after_member_operator () in
            if !started then finish_word !index;
            let rec find i =
              if i + 1 >= n then None
              else if input.[i] = '#' && input.[i + 1] = '>' then Some i
              else find (i + 1)
            in
            match find (!index + 2) with
            | None -> ps_opaque "invalid-structure"
            | Some e ->
                if not member_operator then reset_member ();
                index := e + 1;
                raise Ps_continue
          end;
          if
            char = '#'
            && (at_boundary || !indexable = `Member
               || (in_expression
                  && not
                       (close = Some ']'
                       && String.length !word > 0
                       && (ps_is_letter !word.[0] || !word.[0] = '_')
                       && String.for_all
                            (fun c ->
                              ps_is_name c || List.mem c [ '.'; '#'; '+'; '`'; '\\' ])
                            !word)))
          then begin
            let prev = previous_word () in
            let member_operator = after_member_operator () in
            if
              (match !clause with Some c -> c <> Ps_member | None -> false)
              || ps_ends_with prev "," || member_operator
            then finish_word !index
            else if !words <> [] || !started || !invocation then
              finish_command !index;
            statement_head := not !dangling;
            let newline =
              let rec find i =
                if i >= n then -1
                else if input.[i] = '\n' || input.[i] = '\r' then i
                else find (i + 1)
              in
              find !index
            in
            if newline = -1 then begin
              index := n;
              raise Ps_break
            end;
            index :=
              if input.[newline] = '\r' && ps_at input (newline + 1) = Some '\n'
              then newline + 1
              else newline;
            raise Ps_continue
          end;
          if
            in_expression && !started
            && (char = '>' || (char = '*' && ps_at input (!index + 1) = Some '>'))
          then finish_word !index;
          let redirect =
            if
              (not !started)
              && (char = '>' || char = '*'
                 || (ps_is_digit char
                    && (!words <> []
                       || (ps_at input (!index + 1) = Some '>'
                          && ps_at input (!index + 2) = Some '&'))))
            then ps_redirect input !index
            else `None
          in
          (match redirect with
           | `Invalid -> ps_opaque "invalid-redirect"
           | `Some r ->
               if
                 !redirect_target || !words = []
                 || (match !clause with Some c -> c <> Ps_member | None -> false)
               then ps_opaque "invalid-redirect";
               redirect_target := not (String.contains r '&');
               if !redirect_target then has_file_redirect := true;
               reset_member ();
               index := !index + String.length r - 1;
               command_end := !index + 1;
               raise Ps_continue
           | `None -> ());
          if
            (not !started) && !words = [] && not !invocation
            && not !expression && !clause = None && char = ':'
          then begin
            match ps_label_at input !index with
            | Some len ->
                index := !index + len - 1;
                raise Ps_continue
            | None -> ()
          end;
          if
            (not !started) && not !invocation && !clause = None
            && (if !words = [] then not !expression
                else List.for_all (fun w -> ps_starts w 0 "[") !words)
            && ((char >= 'A' && char <= 'Z') || (char >= 'a' && char <= 'z'))
          then begin
            match ps_keyword_at input !index with
            | Some keyword ->
                let is_keyword =
                  if !words <> [] then
                    (keyword = "param" && ps_word_paren_at input !index "param")
                    || keyword = "class" || keyword = "enum"
                  else
                    (keyword = "param" && ps_word_paren_at input !index "param")
                    || (keyword = "foreach"
                       && ps_word_paren_at input !index "foreach")
                    || (keyword = "until" && !after = Some "do")
                    || ((keyword = "else" || keyword = "elseif")
                       && !after = Some "if")
                    || ((keyword = "catch" || keyword = "finally")
                       && !after = Some "try")
                    || List.mem keyword
                         [
                           "if"; "for"; "while"; "do"; "switch"; "function";
                           "filter"; "workflow"; "parallel"; "sequence";
                           "configuration"; "try"; "begin"; "process"; "end";
                           "clean"; "trap"; "class"; "enum"; "data";
                           "dynamicparam"; "using"; "break"; "continue";
                         ]
                in
                if is_keyword then begin
                  expression :=
                    List.mem keyword [ "class"; "enum"; "break"; "continue" ];
                  clause :=
                    Some
                      (if List.mem keyword [ "using"; "break"; "continue" ]
                       then Ps_member
                       else if
                         keyword = "param" || keyword = "until"
                         || (keyword = "while" && !after = Some "do")
                       then Ps_paren
                       else if keyword = "do" then Ps_do
                       else if keyword = "if" || keyword = "elseif" then Ps_if
                       else if keyword = "try" || keyword = "catch" then Ps_try
                       else if keyword = "switch" then Ps_switch
                       else if keyword = "class" || keyword = "enum" then
                         Ps_clause
                       else Ps_block);
                  after := None;
                  index := !index + String.length keyword - 1;
                  raise Ps_continue
                end;
                if
                  !words = []
                  && List.mem keyword [ "return"; "throw"; "exit" ]
                then begin
                  after := None;
                  index := !index + String.length keyword - 1;
                  raise Ps_continue
                end
            | None -> ()
          end;
          let assign =
            in_expression && !clause = None
            && (char = '='
               || (List.mem char [ '-'; '+'; '*'; '/'; '%' ]
                  && ps_at input (!index + 1) = Some '='))
          in
          if
            assign
            || (in_expression && close = Some ')' && not !started
               && ps_starts_ci input !index "in"
               && ps_boundary_after input (!index + 2))
          then begin
            if assign then finish_word !index;
            words := [];
            raw_words := [];
            word_ends := [];
            expression := false;
            has_file_redirect := false;
            reset_member ();
            if (not assign) || char <> '=' then incr index;
            raise Ps_continue
          end;
          if at_boundary && char = '@' && not (ps_at_opener input (!index + 1))
          then ps_opaque "invalid-structure";
          if
            at_boundary && char = '@'
            && (ps_at input (!index + 1) = Some '\''
               || ps_at input (!index + 1) = Some '"')
          then begin
            if !started then finish_word !index;
            word_start := !index;
            let source, e, here_commands =
              ps_here_string input !index depth budget skipped
            in
            if !words = [] && not !invocation then expression := true;
            nested := !nested @ here_commands;
            word := source;
            started := true;
            index := e;
            finish_word (!index + 1);
            member_chain_start := Some !word_start;
            has_member_access := false;
            indexable := `Closed;
            raise Ps_continue
          end;
          if char = '$' && ps_at input (!index + 1) = Some '{' then begin
            match ps_braced_variable input !index skipped with
            | None -> ps_opaque "invalid-structure"
            | Some e ->
                if
                  (not !started) && !words = [] && not !invocation
                  && hash <> Ps_hash_switch
                then expression := true;
                let dynamic_member = after_member_operator () in
                if dynamic_member then begin
                  indexable := `Closed;
                  has_member_access := true
                end
                else if at_boundary then begin
                  member_chain_start := Some !index;
                  has_member_access := false;
                  indexable := `Closed
                end
                else reset_member ();
                word := !word ^ ps_sub input !index (e + 1 - !index);
                started := true;
                index := e;
                if
                  !expression && not !redirect_target
                  && ps_at input (!index + 1) <> Some '['
                then finish_word (!index + 1);
                raise Ps_continue
          end;
          let opener =
            if
              (char = '$' || (at_boundary && char = '@'))
              && ps_at input (!index + 1) = Some '('
            then Some (!index + 1)
            else if at_boundary && char = '@' && ps_at input (!index + 1) = Some '{'
            then Some (!index + 1)
            else if
              char = '(' || char = '{'
              || (char = '['
                 && (in_expression || !indexable <> `No
                    || ((not !started) && not !invocation
                       && (!words = [] || !clause = Some Ps_block
                          || !clause = Some Ps_try))))
            then Some !index
            else None
          in
          (match opener with
           | Some opener ->
               let token_index = !index in
               let open_char = input.[opener] in
               let dynamic_member_opener = after_member_operator () in
               let prior_indexable = !indexable <> `No in
               let is_method_call =
                 char = '(' && opener = token_index
                 && !member_chain_start <> None
                 && ((!indexable = `Member && !started
                     && not (ps_ends_with !word "." || ps_ends_with !word ":"))
                    || (!indexable = `Closed && not !started
                       && !has_member_access))
               in
               let standalone_block =
                 at_boundary || in_expression || char = '(' || open_char = '{'
               in
               let block_close =
                 if open_char = '(' then ')'
                 else if open_char = '[' then ']'
                 else '}'
               in
               let block_hash =
                 if open_char = '[' then Ps_hash_yes
                 else if char = '@' && open_char = '{' then Ps_hash_yes
                 else if !clause = Some Ps_switch && open_char = '{' then
                   Ps_hash_switch
                 else if !clause = Some Ps_clause && open_char = '{' then
                   Ps_hash_clause
                 else if close = Some ']' && char = '(' && !started then
                   Ps_hash_clause
                 else Ps_hash_no
               in
               if
                 !started
                 && (char = '{' || char = '(' || (char = '@' && at_boundary))
               then begin
                 finish_word !index;
                 if !stop_parsing then begin
                   decr index;
                   raise Ps_continue
                 end;
                 word_start := !index
               end;
               if (not !started) && !words = [] && not !invocation then
                 expression := true;
               let sub_commands, sub_end =
                 ps_scan_list input (opener + 1) (depth + 1) budget
                   (Some block_close) block_hash skipped
               in
               nested := !nested @ sub_commands;
               started := true;
               word := !word ^ ps_sub input !index (sub_end + 1 - !index);
               index := sub_end;
               if is_method_call then begin
                 match !member_chain_start with
                 | Some chain_start ->
                     finish_word (!index + 1);
                     let call_resource =
                       ps_sub input chain_start (sub_end + 1 - chain_start)
                     in
                     let head = ps_sub input chain_start (opener - chain_start) in
                     let args = ps_sub input opener (sub_end + 1 - opener) in
                     nested :=
                       !nested
                       @ [
                           {
                             resource = call_resource;
                             words = [ head; args ];
                             raw_words = [ head; args ];
                             declaration = false;
                             word_ends =
                               [ String.length head; String.length call_resource ];
                             statement_head = false;
                             redirect_word_count = None;
                             redirect_prefix_end = None;
                           };
                         ];
                     indexable := `Closed;
                     has_member_access := false
                 | None -> ()
               end
               else if open_char = '[' then begin
                 indexable := `Closed;
                 if not prior_indexable then
                   member_chain_start := Some token_index;
                 if ps_at input (!index + 1) <> Some '[' then
                   finish_word (!index + 1)
               end
               else if standalone_block then begin
                 finish_word (!index + 1);
                 indexable := `Closed;
                 if not dynamic_member_opener then
                   member_chain_start := Some token_index;
                 has_member_access := dynamic_member_opener
               end;
               if
                 (!clause = Some Ps_paren && char = '(')
                 || (match !clause with
                     | Some c -> c <> Ps_paren && char = '{'
                     | None -> false)
               then begin
                 let completed =
                   match !clause with
                   | Some Ps_do -> Some "do"
                   | Some Ps_if -> Some "if"
                   | Some Ps_try -> Some "try"
                   | _ -> None
                 in
                 clause := Some Ps_member;
                 finish_command (!index + 1);
                 after := completed
               end;
               raise Ps_continue
           | None -> ());
          if Some char = close then raise Ps_break;
          if char = '}' || char = ')' || (char = ']' && in_expression) then
            ps_opaque "invalid-structure";
          if
            (not !started) && !words = []
            && ((char = '&' && ps_at input (!index + 1) <> Some '&')
               || (char = '.'
                  && (match ps_at input (!index + 1) with
                      | None -> true
                      | Some c ->
                          ps_is_space c
                          || List.mem c
                               [ '"'; '\''; '$'; '('; ')'; ','; ';'; '{'; '|';
                                 '}'; '&' ])))
          then begin
            if !invocation then ps_opaque "invalid-structure";
            segment := !index;
            invocation := true;
            after := None;
            raise Ps_continue
          end;
          if ps_is_space char && char <> '\n' && char <> '\r' then begin
            let member_operator = after_member_operator () in
            finish_word !index;
            if not member_operator then reset_member ();
            raise Ps_continue
          end;
          let next = ps_at input (!index + 1) in
          let separator =
            if char = '\r' && next = Some '\n' then Some "\r\n"
            else if (char = '&' && next = Some '&') || (char = '|' && next = Some '|')
            then Some (String.make 2 char)
            else if List.mem char [ ';'; '|'; '&'; '\n'; '\r' ] then
              Some (String.make 1 char)
            else None
          in
          (match separator with
           | Some separator ->
               if
                 close = Some ']'
                 && List.mem separator [ ";"; "|"; "||"; "&&"; "&" ]
               then ps_opaque "invalid-structure";
               if List.mem separator [ "\n"; "\r"; "\r\n" ] then begin
                 let prev = previous_word () in
                 let member_operator = after_member_operator () in
                 if
                   (match !clause with Some c -> c <> Ps_member | None -> false)
                   || ps_ends_with prev "," || member_operator
                 then begin
                   finish_word !index;
                   index := !index + String.length separator - 1;
                   if not member_operator then reset_member ();
                   raise Ps_continue
                 end;
                 if (not !started) && !words = [] && not !invocation then begin
                   index := !index + String.length separator - 1;
                   reset_member ();
                   raise Ps_continue
                 end
               end;
               finish_command
                 ~required:
                   (!dangling
                   || not (List.mem separator [ ";"; "\n"; "\r"; "\r\n" ]))
                 !index;
               dangling :=
                 not (List.mem separator [ ";"; "&"; "\n"; "\r"; "\r\n" ]);
               statement_head := not !dangling;
               index := !index + String.length separator - 1;
               raise Ps_continue
           | None -> ());
          if
            (not !started) && !words = [] && not !invocation
            && hash <> Ps_hash_switch && ps_expression_at input !index
          then expression := true;
          if (at_boundary || after_member_operator ()) && char = '$' then begin
            if ps_indexable_var_at input (!index + 1) then begin
              if after_member_operator () then has_member_access := true
              else begin
                member_chain_start := Some !index;
                has_member_access := false
              end;
              indexable := `Variable
            end
            else reset_member ()
          end
          else if !indexable = `Closed then begin
            indexable :=
              if
                (char = '.' && next <> Some '.'
                && ((match next with
                     | Some c -> not (ps_is_space c)
                     | None -> true)
                   || in_expression))
                || ((not !started) && char = ':' && next = Some ':')
                || ((not !started) && char = '?' && next = Some '.'
                   && ps_at input (!index + 2) <> Some '.'
                   && ((match ps_at input (!index + 2) with
                        | Some c -> not (ps_is_space c)
                        | None -> true)
                      || in_expression))
              then `Member
              else if (not !started) && char = '?' && next = Some '[' then
                `Closed
              else `No;
            if !indexable = `Member then has_member_access := true
            else if !indexable = `No then reset_member ()
          end
          else if !indexable = `Variable then begin
            indexable :=
              if
                (char = '.' && next <> Some '.'
                && ((match next with
                     | Some c -> not (ps_is_space c)
                     | None -> true)
                   || in_expression))
                || (char = ':' && next = Some ':')
              then `Member
              else if
                (char = '.' && next = Some '.')
                || not (ps_is_name_q char || char = ':')
              then `No
              else `Variable;
            if !indexable = `Member then has_member_access := true
            else if !indexable = `No then reset_member ()
          end
          else if !indexable = `Member then begin
            indexable :=
              if char = '.' && next = Some '.' then `No
              else if
                (char = '.'
                && ((match next with
                     | Some c -> not (ps_is_space c)
                     | None -> true)
                   || in_expression))
                || (char = ':'
                   && (next = Some ':' || ps_at input (!index - 1) = Some ':'))
                || (char = '?' && next = Some '.'
                   && ps_at input (!index + 2) <> Some '.')
                || ps_is_name char
              then `Member
              else `No;
            if !indexable = `No then reset_member ()
          end;
          after := None;
          started := true;
          dangling := false;
          word := !word ^ String.make 1 char
        with Ps_continue -> ());
       incr index
     done
   with Ps_break -> ());
  if close <> None && ps_at input !index <> close then
    ps_opaque "invalid-structure";
  if !quote <> None then ps_opaque "unterminated-quote";
  finish_command !index;
  if !redirect_target || !invalid || !dangling then
    ps_opaque "invalid-structure";
  if
    List.exists
      (fun (c : command) -> match c.words with [] | "" :: _ -> true | _ -> false)
      !commands
  then ps_opaque "dynamic-command-name";
  (!commands, !index)

and ps_here_string input start depth budget skipped =
  (* returns (source, end, commands) *)
  let header_end =
    if
      ps_at input start = Some '@'
      && (ps_at input (start + 1) = Some '\''
         || ps_at input (start + 1) = Some '"')
    then
      let i = ref (start + 2) in
      while
        match ps_at input !i with
        | Some c -> ps_is_space c && c <> '\r' && c <> '\n'
        | None -> false
      do
        incr i
      done;
      match ps_at input !i with
      | Some '\r' ->
          Some (if ps_at input (!i + 1) = Some '\n' then !i + 2 else !i + 1)
      | Some '\n' -> Some (!i + 1)
      | _ -> None
    else None
  in
  match header_end with
  | None -> ps_opaque "unterminated-quote"
  | Some body ->
      let quote = input.[start + 1] in
      let commands = ref [] in
      let line_start = ref true in
      let index = ref body in
      let result = ref None in
      while !result = None && !index < String.length input do
        decr budget;
        if !budget < 0 then ps_opaque "invalid-structure";
        if Hashtbl.mem skipped !index then incr index
        else if
          !line_start && input.[!index] = quote
          && ps_at input (!index + 1) = Some '@'
        then begin
          let e =
            if
              !index > body && input.[!index - 1] = '\n'
              && !index >= 2 && input.[!index - 2] = '\r'
            then !index - 2
            else if !index > body then !index - 1
            else !index
          in
          result :=
            Some (ps_sub input body (e - body), !index + 1, !commands)
        end
        else if quote = '"' && input.[!index] = '`' then begin
          match ps_escape input !index false skipped with
          | None -> ps_opaque "unterminated-escape"
          | Some (_, e) ->
              index := e + 1;
              line_start := false
        end
        else if
          quote = '"' && input.[!index] = '$'
          && ps_at input (!index + 1) = Some '{'
        then begin
          match ps_braced_variable input !index skipped with
          | None -> ps_opaque "invalid-structure"
          | Some e ->
              index := e + 1;
              line_start := false
        end
        else if
          quote = '"' && input.[!index] = '$'
          && ps_at input (!index + 1) = Some '('
        then begin
          match ps_sub_expression input (!index + 2) true budget skipped with
          | None -> ps_opaque "invalid-structure"
          | Some (sub_skipped, raw_end) ->
              let sub_commands, sub_end =
                ps_scan_list input (!index + 2) (depth + 1) budget (Some ')')
                  Ps_hash_no sub_skipped
              in
              commands := !commands @ sub_commands;
              index :=
                (match raw_end with
                 | Some r when r > sub_end -> r
                 | _ -> sub_end)
                + 1;
              line_start := false
        end
        else begin
          line_start := input.[!index] = '\r' || input.[!index] = '\n';
          incr index
        end
      done;
      (match !result with
       | Some r -> r
       | None -> ps_opaque "unterminated-quote")

let scan_powershell input =
  if String.length input > max_input_length then Opaque "invalid-structure"
  else if
    let bad =
      [ "\000"; "\194\133"; "\226\128\147"; "\226\128\148"; "\226\128\149";
        "\226\128\152"; "\226\128\153"; "\226\128\154"; "\226\128\155";
        "\226\128\156"; "\226\128\157"; "\226\128\158"; "\239\187\191" ]
    in
    List.exists
      (fun pat ->
        let m = String.length pat in
        let rec find i =
          i + m <= String.length input
          && (String.sub input i m = pat || find (i + 1))
        in
        find 0)
      bad
  then Opaque "invalid-structure"
  else
    let budget = ref (max_input_length * max_depth) in
    try
      let commands, _ =
        ps_scan_list input 0 0 budget None Ps_hash_no (Hashtbl.create 16)
      in
      Scanned commands
    with Ps_opaque reason -> Opaque reason

(* select.ts name/ps *)
let shell_name file =
  let windows =
    String.contains file '\\'
    || ps_ends_with (String.lowercase_ascii file) ".exe"
    || (String.length file >= 3
       && ps_is_letter file.[0] && file.[1] = ':'
       && (file.[2] = '\\' || file.[2] = '/'))
  in
  let base =
    let parts =
      String.split_on_char (if windows then '\\' else '/') file
    in
    let parts =
      if windows then
        List.concat_map (String.split_on_char '/') parts
      else parts
    in
    match List.rev (List.filter (fun p -> p <> "") parts) with
    | last :: _ -> last
    | [] -> file
  in
  let base = String.lowercase_ascii base in
  if windows && ps_ends_with base ".exe" then
    String.sub base 0 (String.length base - 4)
  else base

let is_powershell_shell shell =
  let name = shell_name shell in
  name = "powershell" || name = "pwsh"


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


(* ---------- PowerShell parse (parse.ts powershell branch) ---------- *)

type ps_part = { part_type : string; part_text : string; part_raw : string }

let ps_replace_all s pat repl =
  let m = String.length pat in
  let b = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if !i + m <= String.length s && String.sub s !i m = pat then begin
      Buffer.add_string b repl;
      i := !i + m
    end
    else begin
      Buffer.add_char b s.[!i];
      incr i
    end
  done;
  Buffer.contents b

let ps_contains_sub s pat =
  let m = String.length pat in
  let rec find i =
    i + m <= String.length s && (String.sub s i m = pat || find (i + 1))
  in
  find 0

let ps_parts (item : command) words =
  List.mapi
    (fun index raw ->
      let text =
        if
          (not (ps_contains_sub raw "`$"))
          && (String.contains raw '\'' || String.contains raw '"'
             || String.contains raw '`')
        then
          match List.nth_opt item.words index with Some w -> w | None -> raw
        else ps_replace_all raw "`$" "\000"
      in
      let is_param =
        String.length raw >= 2 && raw.[0] = '-'
        && (ps_is_letter raw.[1] && Char.code raw.[1] < 0x80
           || raw.[1] = '_' || raw.[1] = '?')
        &&
        let rec go i =
          i >= String.length raw
          || raw.[i] = ':'
          || ((ps_is_word raw.[i] && Char.code raw.[i] < 0x80
              || raw.[i] = '?' || raw.[i] = '-')
             && go (i + 1))
        in
        go 2
      in
      if not is_param then
        [ { part_type = "word"; part_text = text; part_raw = raw } ]
      else
        match String.index_opt text ':' with
        | Some colon when colon + 1 < String.length text ->
            let raw_colon = String.index_opt raw ':' in
            [
              {
                part_type = "command_parameter";
                part_text = String.sub text 0 colon;
                part_raw =
                  (match raw_colon with
                   | Some rc -> String.sub raw 0 rc
                   | None -> raw);
              };
              {
                part_type = "word";
                part_text =
                  String.sub text (colon + 1) (String.length text - colon - 1);
                part_raw =
                  (match raw_colon with
                   | Some rc ->
                       String.sub raw (rc + 1) (String.length raw - rc - 1)
                   | None -> raw);
              };
            ]
        | Some colon ->
            [
              {
                part_type = "command_parameter";
                part_text = String.sub text 0 colon;
                part_raw = raw;
              };
            ]
        | None ->
            [ { part_type = "command_parameter"; part_text = text; part_raw = raw } ])
    words
  |> List.concat

let ps_has_dot_wildcard raw =
  let quote = ref None in
  let segment_started = ref false in
  let segment_leading_dot = ref false in
  let segment_glob = ref false in
  let has_quote_escape = ref false in
  let has_unquoted_glob = ref false in
  let record char unquoted_glob =
    if unquoted_glob then has_unquoted_glob := true;
    if !has_quote_escape && !has_unquoted_glob then true
    else if char = '/' || char = '\\' then begin
      segment_started := false;
      segment_leading_dot := false;
      segment_glob := false;
      false
    end
    else begin
      if not !segment_started then begin
        segment_started := true;
        segment_leading_dot := char = '.'
      end;
      if unquoted_glob then segment_glob := true;
      !segment_leading_dot && !segment_glob
    end
  in
  let n = String.length raw in
  let rec go i =
    if i >= n then false
    else
      let c = raw.[i] in
      let next = if i + 1 < n then raw.[i + 1] else '\000' in
      match !quote with
      | Some '\'' ->
          if c = '\'' && next = '\'' then record '\'' false || go (i + 2)
          else if c = '\'' then begin
            quote := None;
            go (i + 1)
          end
          else record c false || go (i + 1)
      | Some '"' ->
          if c = '`' then begin
            has_quote_escape := true;
            if !has_unquoted_glob then true else go (i + 2)
          end
          else if c = '"' && next = '"' then record '"' false || go (i + 2)
          else if c = '"' then begin
            quote := None;
            go (i + 1)
          end
          else record c false || go (i + 1)
      | _ ->
          if c = '`' then record next false || go (i + 2)
          else if c = '\'' || c = '"' then begin
            quote := Some c;
            go (i + 1)
          end
          else record c (c = '*' || c = '?' || c = '[') || go (i + 1)
  in
  go 0

let ps_flag_body text =
  (* strip leading - and trailing : , lowercase *)
  let s = String.lowercase_ascii text in
  let s =
    if String.length s > 0 && s.[0] = '-' then
      String.sub s 1 (String.length s - 1)
    else s
  in
  if String.length s > 0 && s.[String.length s - 1] = ':' then
    String.sub s 0 (String.length s - 1)
  else s

let ps_is_prefix_of body full =
  String.length body <= String.length full
  && String.sub full 0 (String.length body) = body

let ps_literal_flag text =
  let body = ps_flag_body text in
  body = "lp"
  || (String.length body >= 1 && ps_is_prefix_of body "literalpath")
  || (String.length body >= 3 && ps_is_prefix_of body "pspath")

let ps_stack_flag text =
  let body = ps_flag_body text in
  body = "st" || body = "stack"
  || (String.length body > 5 && ps_is_prefix_of body "stackname")

let ps_path_flag text =
  let body = ps_flag_body text in
  List.mem body [ "p"; "pa"; "pat"; "path" ]

let ps_dirname shell =
  let rec last_sep i =
    if i < 0 then None
    else if shell.[i] = '/' || shell.[i] = '\\' then Some i
    else last_sep (i - 1)
  in
  match last_sep (String.length shell - 1) with
  | Some 0 -> String.sub shell 0 1
  | Some i -> String.sub shell 0 i
  | None -> "."

let ps_expand_known ~home value =
  if String.contains value '$' || String.contains value '`' || ps_starts value 0 "("
  then None
  else
    let resolved = String.map (fun c -> if c = '\000' then '$' else c) value in
    if ps_starts resolved 0 "~" then
      match home with
      | None -> Some resolved
      | Some home ->
          if resolved = "~" then Some home
          else if ps_starts resolved 0 "~/" || ps_starts resolved 0 "~\\" then
            Some (home ^ String.sub resolved 1 (String.length resolved - 1))
          else Some resolved
    else Some resolved

let ps_replace_env ~cwd ~home ~shell text =
  (* $env:NAME / ${env:NAME} / $HOME $PWD $PSHOME (braced or bare) *)
  let n = String.length text in
  let b = Buffer.create n in
  let i = ref 0 in
  let name_at j =
    let k = ref j in
    while
      !k < n
      && (ps_is_word text.[!k] && Char.code text.[!k] < 0x80)
    do
      incr k
    done;
    (String.sub text j (!k - j), !k)
  in
  while !i < n do
    if text.[!i] = '$' && !i + 1 < n then begin
      if text.[!i + 1] = '{' then begin
        match String.index_from_opt text (!i + 2) '}' with
        | Some close ->
            let inner = String.sub text (!i + 2) (close - !i - 2) in
            let lower = String.lowercase_ascii inner in
            if ps_starts lower 0 "env:" && String.length inner > 4 then begin
              if home <> None then begin
                let key = String.sub inner 4 (String.length inner - 4) in
                Buffer.add_string b
                  (match Sys.getenv_opt key with Some v -> v | None -> "")
              end
              else Buffer.add_substring b text !i (close + 1 - !i);
              i := close + 1
            end
            else if List.mem lower [ "home"; "pwd"; "pshome" ] then begin
              (match (lower, home) with
               | "pwd", _ -> Buffer.add_string b cwd
               | "home", Some h -> Buffer.add_string b h
               | "pshome", Some _ -> Buffer.add_string b (ps_dirname shell)
               | _ -> Buffer.add_substring b text !i (close + 1 - !i));
              i := close + 1
            end
            else begin
              Buffer.add_char b text.[!i];
              incr i
            end
        | None ->
            Buffer.add_char b text.[!i];
            incr i
      end
      else begin
        let name, j = name_at (!i + 1) in
        let lower = String.lowercase_ascii name in
        if lower = "env" && j < n && text.[j] = ':' then begin
          let key, k = name_at (j + 1) in
          if key <> "" && (ps_is_letter key.[0] || key.[0] = '_') then begin
            if home <> None then
              Buffer.add_string b
                (match Sys.getenv_opt key with Some v -> v | None -> "")
            else Buffer.add_substring b text !i (k - !i);
            i := k
          end
          else begin
            Buffer.add_char b text.[!i];
            incr i
          end
        end
        else if List.mem lower [ "home"; "pwd"; "pshome" ] then begin
          let boundary =
            j >= n || text.[j] = '\\' || text.[j] = '/'
          in
          if boundary then begin
            (match (lower, home) with
             | "pwd", _ -> Buffer.add_string b cwd
             | "home", Some h -> Buffer.add_string b h
             | "pshome", Some _ -> Buffer.add_string b (ps_dirname shell)
             | _ -> Buffer.add_substring b text !i (j - !i));
            i := j
          end
          else begin
            Buffer.add_char b text.[!i];
            incr i
          end
        end
        else begin
          Buffer.add_char b text.[!i];
          incr i
        end
      end
    end
    else begin
      Buffer.add_char b text.[!i];
      incr i
    end
  done;
  Buffer.contents b

let ps_directory_argument ~cwd ~home ~shell value =
  let text =
    let n = String.length value in
    if
      n >= 2
      && (value.[0] = '"' || value.[0] = '\'')
      && value.[n - 1] = value.[0]
    then String.sub value 1 (n - 2)
    else value
  in
  ps_expand_known ~home (ps_replace_env ~cwd ~home ~shell text)

let ps_directory_args ~cwd ~home ~shell parts =
  match parts with
  | [] -> ([], false)
  | head :: rest ->
      if
        List.mem (String.lowercase_ascii head.part_text)
          [ "popd"; "pop-location" ]
      then ([], false)
      else
        let directories = ref [] in
        let path_flag = ref false in
        let literal_flag = ref false in
        let end_of_parameters = ref false in
        let saw_operand = ref false in
        let complete = ref true in
        let stopped = ref false in
        List.iter
          (fun part ->
            if not !stopped then
              if (not !end_of_parameters) && part.part_text = "--" then
                end_of_parameters := true
              else if !path_flag then begin
                saw_operand := true;
                let value =
                  if
                    (not !literal_flag)
                    && (ps_has_dot_wildcard part.part_raw
                       || part.part_text = "-" || part.part_text = "+")
                  then None
                  else ps_directory_argument ~cwd ~home ~shell part.part_text
                in
                (match value with
                 | Some v -> directories := !directories @ [ v ]
                 | None -> complete := false);
                path_flag := false;
                literal_flag := false
              end
              else if
                (not !end_of_parameters)
                && part.part_type = "command_parameter"
              then begin
                if ps_stack_flag part.part_text then begin
                  complete := false;
                  stopped := true
                end
                else begin
                  literal_flag := ps_literal_flag part.part_text;
                  path_flag := !literal_flag || ps_path_flag part.part_text
                end
              end
              else begin
                saw_operand := true;
                let value =
                  if
                    ps_has_dot_wildcard part.part_raw
                    || ((not !end_of_parameters)
                       && (part.part_raw = "-" || part.part_raw = "+"))
                  then None
                  else ps_directory_argument ~cwd ~home ~shell part.part_text
                in
                match value with
                | Some v -> directories := !directories @ [ v ]
                | None -> complete := false
              end)
          rest;
        (!directories, !saw_operand && !complete)

let parse_powershell ?home ~cwd ~shell command =
  match scan_powershell command with
  | Opaque reason -> Opaque_parse reason
  | Scanned scanned ->
      let commands = ref [] in
      let directories = ref [] in
      List.iter
        (fun (item : command) ->
          if item.declaration then ()
          else
            let words =
              match item.redirect_word_count with
              | Some count -> take count item.raw_words
              | None -> item.raw_words
            in
            let foreach_block =
              item.statement_head
              &&
              (match words with
               | head :: _ ->
                   let lower = String.lowercase_ascii head in
                   lower = "foreach" || ps_starts lower 0 "foreach-"
               | [] -> false)
              && List.length words > 1
              && List.for_all
                   (fun w -> ps_starts w 0 "{")
                   (match words with _ :: rest -> rest | [] -> [])
            in
            if foreach_block then ()
            else begin
              let parts = ps_parts item words in
              let directory_command =
                match words with
                | head :: _
                  when List.mem (String.lowercase_ascii head) cwd_commands ->
                    Some parts
                | _ -> None
              in
              let complete =
                match directory_command with
                | Some dc ->
                    let dirs, complete =
                      ps_directory_args ~cwd ~home ~shell dc
                    in
                    directories := !directories @ dirs;
                    complete
                | None -> false
              in
              if not complete then begin
                let selected = prefix words in
                let conventional = String.concat " " selected ^ " *" in
                let end_ =
                  if selected = [] then None
                  else
                    List.nth_opt item.word_ends
                      (List.length selected - 1)
                in
                let save =
                  match end_ with
                  | None -> conventional
                  | Some e ->
                      if Permission.wildcard_match item.resource conventional
                      then conventional
                      else if
                        e < String.length item.resource
                        && item.resource.[e] = '('
                      then String.sub item.resource 0 e ^ "(*"
                      else
                        let boundary =
                          match
                            List.find_opt
                              (fun v ->
                                v >= e
                                && (v >= String.length item.resource
                                   || ps_is_space item.resource.[v]))
                              item.word_ends
                          with
                          | Some v -> v
                          | None -> e
                        in
                        let separator =
                          let i = ref boundary in
                          while
                            !i < String.length item.resource
                            && ps_is_space item.resource.[!i]
                          do
                            incr i
                          done;
                          if !i = boundary then " "
                          else begin
                            let j = ref !i in
                            if
                              !j < String.length item.resource
                              && item.resource.[!j] = '`'
                            then begin
                              let k = ref (!j + 1) in
                              if
                                !k < String.length item.resource
                                && (item.resource.[!k] = '\r'
                                   || item.resource.[!k] = '\n')
                              then begin
                                if
                                  item.resource.[!k] = '\r'
                                  && !k + 1 < String.length item.resource
                                  && item.resource.[!k + 1] = '\n'
                                then k := !k + 2
                                else incr k;
                                while
                                  !k < String.length item.resource
                                  && ps_is_space item.resource.[!k]
                                do
                                  incr k
                                done;
                                j := !k
                              end
                            end;
                            String.sub item.resource boundary (!j - boundary)
                          end
                        in
                        String.sub item.resource 0 boundary ^ separator ^ "*"
                in
                commands :=
                  !commands @ [ { resource = item.resource; save } ]
              end
            end)
        scanned;
      Parsed { commands = !commands; directories = !directories }

let parse ?home ?(shell = "bash") ~cwd command =
  if is_powershell_shell shell then parse_powershell ?home ~cwd ~shell command
  else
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

let requests ?home ?shell ?(once = false) ~cwd ~has_shell_deny command =
  match parse ?home ?shell ~cwd command with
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
              save = (if once then None else Some external_resources);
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
