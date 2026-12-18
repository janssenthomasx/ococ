(* Code Mode OCaml executor (0.1.13, user direction 2026-12-17:
   tool calls are written in OCaml, Bun/JS removed). The model
   writes a program in a confined OCaml subset; this evaluator
   runs it in-process, reverse-calling the host handler for tools
   exactly like the legacy JS host did over NDJSON, so codemode
   semantics (multi-tool orchestration, result backfill, limits,
   tool-call records) are preserved without a JS runtime.

   Language (valid OCaml syntax, confined semantics):
     let a = tools.read {|{"path":"README.md"}|} in
     let b = tools.grep { pattern = "TODO"; path = "." } in
     return (a.content ^ b.output)
   - tools.<path> input / tools.ns.["tool-name"] input: tool call;
     input is a JSON value ({|..|} literal, record {k = v; ..},
     list, string, number, bool, variable, field access).
   - search "query": catalog search, same result as the JS host.
   - fetch "url" / fetch { url = ..; method = ..; headers = ..;
     body = ..; redirect = .. }: fetch extension (always on);
     returns { status; statusText; ok; headers; url; redirected;
     body }.
   - agent { prompt = ..; agent?; model?; label?; schema?;
     retries? }, agent_start { agent?; model?; label? } ->
     { id }, worker_ask { id; prompt; schema?; retries? },
     worker_jobs/worker_stop/worker_close { id }, llm { prompt;
     model?; system?; label?; schema?; retries? }: agents
     extension (codemode_agents), same host calls as agent()/
     agent.start()/llm() in the original.
   - Bun.file_text/Bun.file_bytes/Bun.file_exists/Bun.file_stat/
     Bun.delete "path", Bun.write { path; data; append?;
     createPath? }, Bun.glob { pattern; cwd?; dot?; absolute?;
     onlyFiles? }: bun extension (full codemode).
   - Path.join ["a"; "b"] / Path.resolve ["a"] / Path.relative
     ("a", "c") / Path.normalize/dirname/basename/extname/parse/
     format/isAbsolute/matchesGlob, Path.sep, Path.delimiter,
     Path.posix.* / Path.win32.*: path extension (full codemode);
     resolve/relative resolve from the session directory.
   - repl mode: top-level let bindings persist across calls
     (redeclarable), seeded from [context.bindings].
   - inputs.<name>, session_id: input blocks / calling session.
   - let/if/fun, lists, tuples, ^ + - * / mod, comparisons,
     && || not, field x.f, index x.(i) / x.[i], List.map/filter/
     length/fold_left, String.concat/length, json_of_string,
     string_of_json, log "msg".
   - all [fun () -> ..; fun () -> ..]: independent calls run on
     threads concurrently (Promise.all analogue), results in order.
   No IO, no imports, no timers: external access only via tools. *)

type value =
  | Json of Message.json
  | Closure of string * expr * env
  | Builtin of string
  (* fetch.ts StreamingResponse: head fields as JSON plus the host
     handle of the still-live body. [r.body] collects the rest
     (text()), [fetch_read r] takes one chunk, [fetch_cancel r]
     drops it. *)
  | Response of Message.json * string

and expr =
  | Lit of Message.json
  | Var of string
  | Tool of string (* dotted path *)
  | Field of expr * string
  | Index of expr * expr
  | List_lit of expr list
  | Tuple of expr list
  | Record of (string * expr) list
  | Let of string * expr * expr
  | If of expr * expr * expr
  | Fun of string * expr
  | App of expr * expr
  | Binop of string * expr * expr
  | Unop of string * expr
  | Seq of expr * expr
  | Builtin_expr of string

and env = (string * value) list

exception Eval_error of string

let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number raw -> (
      match int_of_string_opt raw with
      | Some i -> Message.Int i
      | None -> Message.Float (float_of_string raw))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let parse_json_message s =
  match Json.parse s with
  | Ok json -> Ok (message_of_json json)
  | Error e -> Error (Json.error_to_string e)

let string_of_json_message json = Json.to_string (json_of_message json)


let error fmt = Printf.ksprintf (fun s -> raise (Eval_error s)) fmt

(* ---------- lexer ---------- *)

type token =
  | TIdent of string
  | TString of string
  | TJson of string
  | TInt of int
  | TFloat of float
  | TSymbol of string
  | TEOF

let lex src =
  let n = String.length src in
  let pos = ref 0 in
  let tokens = ref [] in
  let push t = tokens := t :: !tokens in
  let peek_at k = if !pos + k < n then src.[!pos + k] else '\000' in
  let is_ident_start c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
  in
  let is_ident c = is_ident_start c || (c >= '0' && c <= '9') || c = '\'' in
  while !pos < n do
    let c = src.[!pos] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then incr pos
    else if c = '(' && peek_at 1 = '*' then begin
      (* nested OCaml comment *)
      let depth = ref 1 in
      pos := !pos + 2;
      while !depth > 0 && !pos < n do
        if src.[!pos] = '(' && peek_at 1 = '*' then begin
          incr depth;
          pos := !pos + 2
        end
        else if src.[!pos] = '*' && peek_at 1 = ')' then begin
          decr depth;
          pos := !pos + 2
        end
        else incr pos
      done
    end
    else if c = '{' && peek_at 1 = '|' then begin
      (* {|json|} quoted string, optional tag {|tag|..|tag|} *)
      let start = !pos + 2 in
      let j = ref start in
      while !j < n && is_ident_start src.[!j] do
        incr j
      done;
      let tag = String.sub src start (!j - start) in
      if (!j < n && src.[!j] = '|') || tag = "" then begin
        let body_start = if tag = "" then start else !j + 1 in
        let closer = "|" ^ tag ^ "}" in
        let clen = String.length closer in
        let k = ref body_start in
        let found = ref false in
        while (not !found) && !k + clen <= n do
          if String.sub src !k clen = closer then found := true else incr k
        done;
        if not !found then error "unterminated {| |} literal";
        push (TJson (String.sub src body_start (!k - body_start)));
        pos := !k + clen
      end
      else begin
        push (TSymbol "{");
        incr pos
      end
    end
    else if c = '"' then begin
      incr pos;
      let buf = Buffer.create 64 in
      let rec loop () =
        if !pos >= n then error "unterminated string";
        match src.[!pos] with
        | '"' -> incr pos
        | '\\' ->
            incr pos;
            (match src.[!pos] with
             | 'n' -> Buffer.add_char buf '\n'
             | 't' -> Buffer.add_char buf '\t'
             | 'r' -> Buffer.add_char buf '\r'
             | '\\' -> Buffer.add_char buf '\\'
             | '"' -> Buffer.add_char buf '"'
             | other -> Buffer.add_char buf other);
            incr pos;
            loop ()
        | ch ->
            Buffer.add_char buf ch;
            incr pos;
            loop ()
      in
      loop ();
      push (TString (Buffer.contents buf))
    end
    else if c >= '0' && c <= '9' then begin
      let start = !pos in
      while
        !pos < n
        && ((src.[!pos] >= '0' && src.[!pos] <= '9') || src.[!pos] = '_')
      do
        incr pos
      done;
      let is_float = ref false in
      if !pos < n && src.[!pos] = '.' && peek_at 1 >= '0' && peek_at 1 <= '9'
      then begin
        is_float := true;
        incr pos;
        while !pos < n && src.[!pos] >= '0' && src.[!pos] <= '9' do
          incr pos
        done
      end;
      let text =
        String.concat ""
          (String.split_on_char '_' (String.sub src start (!pos - start)))
      in
      if !is_float then push (TFloat (float_of_string text))
      else push (TInt (int_of_string text))
    end
    else if is_ident_start c then begin
      let start = !pos in
      while !pos < n && is_ident src.[!pos] do
        incr pos
      done;
      push (TIdent (String.sub src start (!pos - start)))
    end
    else begin
      let two = String.sub src !pos (min 2 (n - !pos)) in
      if
        List.mem two
          [ "->"; ";;"; "<>"; "<="; ">="; "&&"; "||"; ".("; ".["; ":=" ]
      then begin
        push (TSymbol two);
        pos := !pos + 2
      end
      else begin
        push (TSymbol (String.make 1 c));
        incr pos
      end
    end
  done;
  Array.of_list (List.rev !tokens @ [ TEOF ])

(* ---------- parser (precedence climbing) ---------- *)

type parser = { toks : token array; mutable i : int }

let peek p = p.toks.(p.i)
let next p =
  let t = p.toks.(p.i) in
  if p.i < Array.length p.toks - 1 then p.i <- p.i + 1;
  t

let expect_sym p s =
  match next p with
  | TSymbol s' when s' = s -> ()
  | _ -> error "expected %s" s

let expect_ident p =
  match next p with TIdent s -> s | _ -> error "expected identifier"

let rec parse_program p =
  (* sequence of let ;; / expr ;; / final expr, optional return *)
  let rec go () =
    match peek p with
    | TEOF -> Lit Message.Null
    | TIdent "return" ->
        ignore (next p);
        parse_expr p
    | TIdent "let" ->
        ignore (next p);
        let name = expect_ident p in
        expect_sym p "=";
        let bound = parse_expr p in
        (match peek p with
         | TIdent "in" ->
             ignore (next p);
             Let (name, bound, go ())
         | TSymbol ";;" ->
             ignore (next p);
             Let (name, bound, go ())
         | TEOF -> Let (name, bound, Var name)
         | _ -> error "expected in or ;; after let binding")
    | _ ->
        let e = parse_expr p in
        (match peek p with
         | TSymbol ";;" ->
             ignore (next p);
             (match peek p with TEOF -> e | _ -> Seq (e, go ()))
         | TSymbol ";" ->
             ignore (next p);
             Seq (e, go ())
         | TEOF -> e
         | TIdent "return" -> Seq (e, go ())
         | _ -> e)
  in
  go ()

and parse_expr p = parse_or p

and parse_or p =
  let rec go left =
    match peek p with
    | TSymbol "||" ->
        ignore (next p);
        go (Binop ("||", left, parse_and p))
    | _ -> left
  in
  go (parse_and p)

and parse_and p =
  let rec go left =
    match peek p with
    | TSymbol "&&" ->
        ignore (next p);
        go (Binop ("&&", left, parse_cmp p))
    | _ -> left
  in
  go (parse_cmp p)

and parse_cmp p =
  let left = parse_concat p in
  match peek p with
  | TSymbol (("=" | "<>" | "<" | ">" | "<=" | ">=") as op) ->
      ignore (next p);
      Binop (op, left, parse_concat p)
  | _ -> left

and parse_concat p =
  let left = parse_add p in
  match peek p with
  | TSymbol "^" ->
      ignore (next p);
      Binop ("^", left, parse_concat p)
  | _ -> left

and parse_add p =
  let rec go left =
    match peek p with
    | TSymbol ("+" as op) | TSymbol ("-" as op) ->
        ignore (next p);
        go (Binop (op, left, parse_mul p))
    | _ -> left
  in
  go (parse_mul p)

and parse_mul p =
  let rec go left =
    match peek p with
    | TSymbol ("*" as op) | TSymbol ("/" as op) ->
        ignore (next p);
        go (Binop (op, left, parse_app p))
    | TIdent "mod" ->
        ignore (next p);
        go (Binop ("mod", left, parse_app p))
    | _ -> left
  in
  go (parse_app p)

and starts_atom = function
  | TString _ | TJson _ | TInt _ | TFloat _ -> true
  | TSymbol ("(" | "[" | "{") -> true
  | TIdent ("let" | "if" | "fun" | "in" | "then" | "else" | "mod") -> false
  | TIdent _ -> true
  | _ -> false

and parse_app p =
  let rec go f =
    if starts_atom (peek p) then go (App (f, parse_postfix p)) else f
  in
  go (parse_postfix p)

and parse_postfix p =
  let rec go e =
    match peek p with
    | TSymbol "." -> (
        ignore (next p);
        match peek p with
        | TSymbol "[" ->
            ignore (next p);
            (match next p with
             | TString name ->
                 expect_sym p "]";
                 (* tools.ns.["tool-name"] path extension *)
                 (match e with
                  | Tool path -> go (Tool (path ^ "." ^ name))
                  | _ -> go (Field (e, name)))
             | _ -> error "expected string in .[ ]")
        | TIdent field ->
            ignore (next p);
            (match e with
             | Tool path -> go (Tool (path ^ "." ^ field))
             | Var "tools" -> go (Tool field)
             | Var "Tools" -> go (Tool field)
             | Var (("List" | "String" | "Json") as m) ->
                 go (Builtin_expr (m ^ "." ^ field))
             | Var "Bun" -> go (Builtin_expr ("bun_" ^ field))
             | Var ("Path" | "path") -> go (Builtin_expr ("path_" ^ field))
             | Builtin_expr ("path_posix" | "path_win32" as flavor) ->
                 go (Builtin_expr (flavor ^ "_" ^ field))
             | Var "agent" when field = "start" ->
                 go (Builtin_expr "agent_start")
             | _ -> go (Field (e, field)))
        | _ -> error "expected field after .")
    | TSymbol ".(" ->
        ignore (next p);
        let idx = parse_expr p in
        expect_sym p ")";
        go (Index (e, idx))
    | TSymbol ".[" ->
        ignore (next p);
        let idx = parse_expr p in
        expect_sym p "]";
        (match (e, idx) with
         | Tool path, Lit (Message.String name) ->
             go (Tool (path ^ "." ^ name))
         | (Var "tools" | Var "Tools"), Lit (Message.String name) ->
             go (Tool name)
         | _ -> go (Index (e, idx)))
    | _ -> e
  in
  go (parse_atom p)

and parse_atom p =
  match next p with
  | TString s -> Lit (Message.String s)
  | TJson s -> (
      match parse_json_message s with
      | Ok json -> Lit json
      | Error e -> error "invalid JSON literal: %s" e)
  | TInt i -> Lit (Message.Int i)
  | TFloat f -> Lit (Message.Float f)
  | TIdent "true" -> Lit (Message.Bool true)
  | TIdent "false" -> Lit (Message.Bool false)
  | TIdent "null" -> Lit Message.Null
  | TIdent "let" ->
      let name = expect_ident p in
      expect_sym p "=";
      let bound = parse_expr p in
      (match next p with
       | TIdent "in" -> Let (name, bound, parse_expr p)
       | _ -> error "expected in")
  | TIdent "if" ->
      let cond = parse_expr p in
      (match next p with
       | TIdent "then" -> ()
       | _ -> error "expected then");
      let then_e = parse_expr p in
      (match peek p with
       | TIdent "else" ->
           ignore (next p);
           If (cond, then_e, parse_expr p)
       | _ -> If (cond, then_e, Lit Message.Null))
  | TIdent "fun" ->
      let param =
        match peek p with
        | TSymbol "(" ->
            ignore (next p);
            expect_sym p ")";
            "()"
        | _ -> expect_ident p
      in
      expect_sym p "->";
      Fun (param, parse_expr p)
  | TIdent "not" -> Unop ("not", parse_postfix p)
  | TIdent name -> Var name
  | TSymbol "(" -> (
      match peek p with
      | TSymbol ")" ->
          ignore (next p);
          Lit Message.Null
      | _ ->
          let first = parse_expr p in
          (match peek p with
           | TSymbol "," ->
               let rec rest acc =
                 match peek p with
                 | TSymbol "," ->
                     ignore (next p);
                     rest (parse_expr p :: acc)
                 | _ -> List.rev acc
               in
               let items = rest [ first ] in
               expect_sym p ")";
               Tuple items
           | _ ->
               expect_sym p ")";
               first))
  | TSymbol "[" ->
      let rec items acc =
        match peek p with
        | TSymbol "]" ->
            ignore (next p);
            List_lit (List.rev acc)
        | _ ->
            let e = parse_expr p in
            (match peek p with
             | TSymbol ";" -> ignore (next p)
             | _ -> ());
            items (e :: acc)
      in
      items []
  | TSymbol "{" ->
      let rec fields acc =
        match peek p with
        | TSymbol "}" ->
            ignore (next p);
            Record (List.rev acc)
        | _ ->
            let name =
              match next p with
              | TIdent s -> s
              | TString s -> s
              | _ -> error "expected record field name"
            in
            expect_sym p "=";
            let e = parse_expr p in
            (match peek p with
             | TSymbol ";" -> ignore (next p)
             | _ -> ());
            fields ((name, e) :: acc)
      in
      fields []
  | TSymbol "-" -> Unop ("-", parse_atom p)
  | _ -> error "unexpected token in codemode program"

let parse src =
  let p = { toks = lex src; i = 0 } in
  parse_program p

let looks_like_ocaml src =
  let contains needle =
    let n = String.length src and m = String.length needle in
    let rec go i =
      i + m <= n && (String.sub src i m = needle || go (i + 1))
    in
    go 0
  in
  (* OCaml markers that JS codemode programs do not produce:
     quoted JSON literals, let..in bindings, session_id/inputs.
     field access, string concat. Bare [let] is JS too. *)
  contains "{|"
  || contains " ;;"
  || (contains "let " && (contains " in\n" || contains " in " ))
  || contains "session_id"
  || contains "fetch {"
  || contains "fetch \""
  || contains "agent {"
  || contains "llm {"
  || contains "agent_start"
  || contains "Bun.file_" || contains "Bun.write {"
  || contains "Bun.glob {" || contains "Bun.delete "
  || contains "inputs."
  || contains "Path."
  || contains " ^ "

(* ---------- evaluator ---------- *)

type context = {
  call_tool : string -> Message.json -> (Message.json, string) result;
  search : Message.json -> Message.json;
  inputs : (string * string) list;
  session_id : string;
  log : string -> unit;
  (* Extension globals present (Codemode.run_extensions): "fetch"
     always, "agents" / "bun" / "path" by mode. A global whose
     extension is absent is unbound, as in the original. *)
  extensions : string list;
  (* Host extension call: method ("fetch" | "agent" | "llm" |
     "agent_start" | "worker_ask" | "worker_jobs" | "worker_stop" |
     "worker_close" | "bun_*") and its argument list, journaled by
     the caller exactly like the original reverse calls. *)
  host_call : string -> Message.json list -> (Message.json, string) result;
  (* Repl bindings carried in from earlier calls (empty when the
     repl extension is off). *)
  bindings : (string * value) list;
  (* Session working directory for Path.resolve/relative
     (path.ts workingContext); "" = no Location. *)
  directory : string;
}

let json_of_value = function
  | Json json -> json
  | Response (json, _) -> json
  | Closure _ | Builtin _ -> error "function value is not JSON data"

let truthy = function
  | Message.Bool b -> b
  | Message.Null -> false
  | Message.Int 0 -> false
  | Message.String "" -> false
  | _ -> true

let as_float = function
  | Message.Int i -> float_of_int i
  | Message.Float f -> f
  | _ -> error "expected a number"

let as_string = function
  | Message.String s -> s
  | Message.Int i -> string_of_int i
  | Message.Float f -> Printf.sprintf "%g" f
  | Message.Bool b -> string_of_bool b
  | other -> string_of_json_message other

let rec eval ctx env = function
  | Lit json -> Json json
  | Var name -> (
      match List.assoc_opt name env with
      | Some value -> value
      | None -> (
          match name with
          | "search" | "all" | "log" | "json_of_string"
          | "string_of_json" ->
              Builtin name
          | "fetch" when List.mem "fetch" ctx.extensions -> Builtin name
          | ("fetch_read" | "fetch_text" | "fetch_json" | "fetch_cancel")
            when List.mem "fetch" ctx.extensions ->
              Builtin name
          | ("agent" | "llm" | "agent_start" | "worker_ask" | "worker_jobs"
            | "worker_stop" | "worker_close")
            when List.mem "agents" ctx.extensions ->
              Builtin name
          | "session_id" | "sessionID" ->
              Json (Message.String ctx.session_id)
          | "inputs" ->
              Json
                (Message.Object
                   (List.map
                      (fun (k, v) -> (k, Message.String v))
                      ctx.inputs))
          | _ -> error "unbound value %s" name))
  | Tool path -> Builtin ("tool:" ^ path)
  | Builtin_expr name -> (
      (* Path.sep / Path.delimiter are values, not functions *)
      match name with
      | "path_sep" | "path_delimiter" | "path_posix_sep"
      | "path_posix_delimiter" | "path_win32_sep" | "path_win32_delimiter" ->
          if not (List.mem "path" ctx.extensions) then
            error "unbound value Path"
          else
            let flavor =
              if String.length name > 11 && String.sub name 5 6 = "win32_" then
                Codemode_path.Win32
              else Codemode_path.Posix
            in
            Json
              (Message.String
                 (if Filename.check_suffix name "delimiter" then
                    Codemode_path.delimiter flavor
                  else Codemode_path.sep flavor))
      | _ -> Builtin name)
  | Field (e, field) -> (
      match eval ctx env e with
      | Response (json, handle) -> (
          match field with
          | "body" -> (
              match ctx.host_call "fetch_text" [ Message.String handle ] with
              | Ok json -> Json json
              | Error message -> error "%s" message)
          | "text" | "json" | "read" | "cancel" ->
              Builtin ("fetch_" ^ field ^ ":" ^ handle)
          | _ -> (
              match json with
              | Message.Object fields -> (
                  match List.assoc_opt field fields with
                  | Some json -> Json json
                  | None -> Json Message.Null)
              | _ -> Json Message.Null))
      | value -> (
          match json_of_value value with
          | Message.Object fields -> (
              match List.assoc_opt field fields with
              | Some json -> Json json
              | None -> Json Message.Null)
          | _ -> error "field access .%s on a non-object" field))
  | Index (e, idx) -> (
      let target = json_of_value (eval ctx env e) in
      let index = json_of_value (eval ctx env idx) in
      match (target, index) with
      | Message.Array items, Message.Int i ->
          if i >= 0 && i < List.length items then Json (List.nth items i)
          else Json Message.Null
      | Message.Object fields, Message.String key -> (
          match List.assoc_opt key fields with
          | Some json -> Json json
          | None -> Json Message.Null)
      | Message.String s, Message.Int i ->
          if i >= 0 && i < String.length s then
            Json (Message.String (String.make 1 s.[i]))
          else Json Message.Null
      | _ -> error "invalid index operation")
  | List_lit items ->
      Json
        (Message.Array
           (List.map (fun e -> json_of_value (eval ctx env e)) items))
  | Tuple items ->
      Json
        (Message.Array
           (List.map (fun e -> json_of_value (eval ctx env e)) items))
  | Record fields ->
      Json
        (Message.Object
           (List.map
              (fun (k, e) -> (k, json_of_value (eval ctx env e)))
              fields))
  | Let (name, bound, body) ->
      let value = eval ctx env bound in
      eval ctx ((name, value) :: env) body
  | If (cond, then_e, else_e) ->
      if truthy (json_of_value (eval ctx env cond)) then
        eval ctx env then_e
      else eval ctx env else_e
  | Fun (param, body) -> Closure (param, body, env)
  | Seq (first, rest) ->
      ignore (eval ctx env first);
      eval ctx env rest
  | Unop ("not", e) ->
      Json (Message.Bool (not (truthy (json_of_value (eval ctx env e)))))
  | Unop ("-", e) -> (
      match json_of_value (eval ctx env e) with
      | Message.Int i -> Json (Message.Int (-i))
      | Message.Float f -> Json (Message.Float (-.f))
      | _ -> error "unary - on a non-number")
  | Unop (op, _) -> error "unknown unary operator %s" op
  | Binop ("&&", left, right) ->
      if truthy (json_of_value (eval ctx env left)) then
        Json (Message.Bool (truthy (json_of_value (eval ctx env right))))
      else Json (Message.Bool false)
  | Binop ("||", left, right) ->
      if truthy (json_of_value (eval ctx env left)) then
        Json (Message.Bool true)
      else
        Json (Message.Bool (truthy (json_of_value (eval ctx env right))))
  | Binop (op, left, right) ->
      let l = json_of_value (eval ctx env left) in
      let r = json_of_value (eval ctx env right) in
      Json (binop op l r)
  | App (f, arg) -> apply ctx env (eval ctx env f) arg

and binop op l r =
  match op with
  | "^" -> Message.String (as_string l ^ as_string r)
  | "+" | "-" | "*" | "/" | "mod" -> (
      match (l, r) with
      | Message.Int a, Message.Int b ->
          Message.Int
            (match op with
             | "+" -> a + b
             | "-" -> a - b
             | "*" -> a * b
             | "/" -> if b = 0 then error "division by zero" else a / b
             | _ -> if b = 0 then error "mod by zero" else a mod b)
      | _ ->
          let a = as_float l and b = as_float r in
          Message.Float
            (match op with
             | "+" -> a +. b
             | "-" -> a -. b
             | "*" -> a *. b
             | "/" -> a /. b
             | _ -> mod_float a b))
  | "=" -> Message.Bool (l = r)
  | "<>" -> Message.Bool (l <> r)
  | "<" -> Message.Bool (as_float l < as_float r)
  | ">" -> Message.Bool (as_float l > as_float r)
  | "<=" -> Message.Bool (as_float l <= as_float r)
  | ">=" -> Message.Bool (as_float l >= as_float r)
  | _ -> error "unknown operator %s" op

and apply ctx env fn arg_expr =
  match fn with
  | Closure (param, body, captured) ->
      let arg = eval ctx env arg_expr in
      eval ctx ((param, arg) :: captured) body
  | Builtin name -> apply_builtin ctx env name arg_expr
  | Json _ | Response _ -> error "attempt to call a non-function value"

and apply_builtin ctx env name arg_expr =
  let arg () = eval ctx env arg_expr in
  let arg_json () = json_of_value (arg ()) in
  if String.length name > 5 && String.sub name 0 5 = "tool:" then begin
    let path = String.sub name 5 (String.length name - 5) in
    match ctx.call_tool path (arg_json ()) with
    | Ok json -> Json json
    | Error message -> error "%s" message
  end
  else
    match name with
    | "lostNative" ->
        error
          "This binding was a function saved from an earlier session and            cannot be called; redefine it."
    | "search" -> Json (ctx.search (arg_json ()))
    | "log" ->
        ctx.log (as_string (arg_json ()));
        Json Message.Null
    | "json_of_string" -> (
        match parse_json_message (as_string (arg_json ())) with
        | Ok json -> Json json
        | Error e -> error "json_of_string: %s" e)
    | "string_of_json" ->
        Json (Message.String (string_of_json_message (arg_json ())))
    | "all" -> (
        match arg_expr with
        | List_lit thunks ->
            let results = Array.make (List.length thunks) Message.Null in
            let failures = Array.make (List.length thunks) None in
            let threads =
              List.mapi
                (fun i thunk ->
                  Thread.create
                    (fun () ->
                      try
                        results.(i) <-
                          json_of_value
                            (apply ctx env (eval ctx env thunk)
                               (Lit Message.Null))
                      with Eval_error message ->
                        failures.(i) <- Some message)
                    ())
                thunks
            in
            List.iter Thread.join threads;
            (match Array.to_list failures |> List.find_map (fun x -> x) with
             | Some message -> error "%s" message
             | None -> Json (Message.Array (Array.to_list results)))
        | _ -> error "all takes a list of fun () -> .. thunks")
    | "fetch" | "agent" | "llm" | "agent_start" | "worker_ask"
    | "worker_jobs" | "worker_stop" | "worker_close" ->
        let args =
          match (name, arg_json ()) with
          | "fetch", Message.String url -> [ Message.String url ]
          | "fetch", Message.Object fields -> (
              match List.assoc_opt "url" fields with
              | Some (Message.String url) ->
                  [
                    Message.String url;
                    Message.Object (List.remove_assoc "url" fields);
                  ]
              | _ -> error "fetch needs a url string")
          | ("agent" | "llm"), Message.String prompt ->
              [ Message.String prompt ]
          | ("agent" | "llm"), Message.Object fields -> (
              match List.assoc_opt "prompt" fields with
              | Some (Message.String prompt) ->
                  [
                    Message.String prompt;
                    Message.Object (List.remove_assoc "prompt" fields);
                  ]
              | _ -> error "%s needs a prompt string" name)
          | "agent_start", Message.Null -> [ Message.Object [] ]
          | "agent_start", (Message.Object _ as options) -> [ options ]
          | ( ("worker_ask" | "worker_jobs" | "worker_stop" | "worker_close"),
              Message.Object fields ) -> (
              match List.assoc_opt "id" fields with
              | Some (Message.String id) ->
                  let rest = List.remove_assoc "id" fields in
                  if name = "worker_ask" then
                    match List.assoc_opt "prompt" rest with
                    | Some (Message.String prompt) ->
                        [
                          Message.String id;
                          Message.String prompt;
                          Message.Object (List.remove_assoc "prompt" rest);
                        ]
                    | _ -> error "worker_ask needs a prompt string"
                  else [ Message.String id ]
              | _ -> error "%s needs an id string" name)
          | _ -> error "%s: invalid argument" name
        in
        (match ctx.host_call name args with
         | Ok (Message.Object fields as json) when name = "fetch" -> (
             match List.assoc_opt "__handle" fields with
             | Some (Message.String handle) -> Response (json, handle)
             | _ -> Json json)
         | Ok json -> Json json
         | Error message -> error "%s" message)
    | ("fetch_read" | "fetch_text" | "fetch_json" | "fetch_cancel") as op ->
        let handle =
          match arg () with
          | Response (_, handle) -> handle
          | Json (Message.String handle) -> handle
          | Json (Message.Object fields) -> (
              match List.assoc_opt "__handle" fields with
              | Some (Message.String handle) -> handle
              | _ -> error "%s needs a fetch response" op)
          | _ -> error "%s needs a fetch response" op
        in
        (match ctx.host_call op [ Message.String handle ] with
         | Ok json -> Json json
         | Error message -> error "%s" message)
    | _ when
        (String.length name > 11
         && (String.sub name 0 11 = "fetch_text:"
            || String.sub name 0 11 = "fetch_json:"
            || String.sub name 0 11 = "fetch_read:"))
        || (String.length name > 13
            && String.sub name 0 13 = "fetch_cancel:") ->
        let colon = String.index name ':' in
        let op = String.sub name 0 colon in
        let handle =
          String.sub name (colon + 1) (String.length name - colon - 1)
        in
        (match ctx.host_call op [ Message.String handle ] with
         | Ok json -> Json json
         | Error message -> error "%s" message)
    | _ when String.length name > 5 && String.sub name 0 5 = "path_" ->
        if not (List.mem "path" ctx.extensions) then
          error "unbound value Path"
        else
          let rest = String.sub name 5 (String.length name - 5) in
          let flavor, fn, base =
            if String.length rest > 6 && String.sub rest 0 6 = "posix_" then
              ( Codemode_path.Posix,
                String.sub rest 6 (String.length rest - 6),
                "/" )
            else if String.length rest > 6 && String.sub rest 0 6 = "win32_" then
              ( Codemode_path.Win32,
                String.sub rest 6 (String.length rest - 6),
                "\\" )
            else (Codemode_path.Posix, rest, ctx.directory)
          in
          if (fn = "resolve" || fn = "relative") && base = "" then
            error "Code Mode path needs a Location."
          else
            (match Codemode_path.call flavor ~base fn (arg_json ()) with
             | Ok json -> Json json
             | Error message -> error "%s" message)
    | _
      when String.length name > 4 && String.sub name 0 4 = "bun_" ->
        if not (List.mem "bun" ctx.extensions) then
          error "unbound value Bun"
        else
          (match ctx.host_call name [ arg_json () ] with
           | Ok json -> Json json
           | Error message -> error "%s" message)
    | "List.length" -> (
        match arg_json () with
        | Message.Array items -> Json (Message.Int (List.length items))
        | _ -> error "List.length on a non-list")
    | "String.length" ->
        Json (Message.Int (String.length (as_string (arg_json ()))))
    | "List.map" | "List.filter" -> partial_list name (arg ())
    | "String.concat" -> partial_concat (as_string (arg_json ()))
    | "__apply_concat" -> (
        let sep =
          match List.assoc_opt "__sep" env with
          | Some (Json (Message.String s)) -> s
          | _ -> ""
        in
        match arg_json () with
        | Message.Array items ->
            Json
              (Message.String
                 (String.concat sep (List.map as_string items)))
        | _ -> error "String.concat on a non-list")
    | _ when
        String.length name > 13 && String.sub name 0 13 = "__apply_list:" ->
        let kind = String.sub name 13 (String.length name - 13) in
        let fn =
          match List.assoc_opt "__fn" env with
          | Some fn -> fn
          | None -> error "internal partial state lost"
        in
        (match arg_json () with
         | Message.Array items ->
             let apply_item item =
               json_of_value (apply ctx env fn (Lit item))
             in
             if kind = "List.map" then
               Json (Message.Array (List.map apply_item items))
             else
               Json
                 (Message.Array
                    (List.filter
                       (fun item -> truthy (apply_item item))
                       items))
         | _ -> error "%s on a non-list" kind)
    | _ -> error "unknown builtin %s" name

and partial_list name fn =
  Closure
    ( "__items",
      App (Builtin_expr ("__apply_list:" ^ name), Var "__items"),
      [ ("__fn", fn) ] )

and partial_concat sep =
  Closure
    ( "__items",
      App (Builtin_expr "__apply_concat", Var "__items"),
      [ ("__sep", Json (Message.String sep)) ] )

(* Run a program seeded with [ctx.bindings]; returns the result and
   the top-level let bindings the program made (redeclaration
   replaces, later wins), for the repl to persist. A binding whose
   value is a closure/builtin is returned as-is; the caller turns
   it into a LostNative placeholder when saving. *)
(* Parse errors fail before anything runs (repl.ts failedBeforeRun:
   no bindings change); runtime errors keep the bindings made
   before the error, as the original commits them. *)
exception Parse_failure of string

let run_with_bindings ctx code =
  let collected = ref [] in
  try
    let program =
      try parse code with Eval_error message -> raise (Parse_failure message)
    in
    let rec top env = function
      | Let (name, bound, body) ->
          let value = eval ctx env bound in
          collected :=
            (name, value) :: List.remove_assoc name !collected;
          top ((name, value) :: env) body
      | Seq (first, rest) ->
          ignore (eval ctx env first);
          top env rest
      | expr -> eval ctx env expr
    in
    let value = top ctx.bindings program in
    (Ok (json_of_value value), List.rev !collected)
  with
  | Parse_failure message -> (Error message, [])
  | Eval_error message -> (Error message, List.rev !collected)

let run ctx code = fst (run_with_bindings ctx code)
