(* Minimal JavaScript subset evaluator for automation "code"
   actions. The original runs these through its JS codemode
   runtime; opencode-fast removed Bun/Node, so stored automation
   programs (return { state: ... } over [input]) would all fail
   with the codemode migration error. This covers the pure
   data-transformation subset automations use: declarations,
   return/if, object/array literals, member access with ?.,
   ??/||/&&, arithmetic/comparison, ternary, template strings,
   and a few Math/String/Number/JSON builtins. Anything else
   (tool calls, loops over host APIs, classes) is a loud error,
   never a silent wrong answer. Values are Message.json. *)

type value = Message.json

exception Js_error of string

let error fmt = Printf.ksprintf (fun s -> raise (Js_error s)) fmt

type token =
  | TNum of float
  | TStr of string
  | TIdent of string
  | TPunct of string
  | TTemplate of (string * string) list (* literal, expr-source pairs + tail *)
  | TEof

let lex (src : string) : token array =
  let n = String.length src in
  let pos = ref 0 in
  let toks = ref [] in
  let push t = toks := t :: !toks in
  let peek_at k = if !pos + k < n then src.[!pos + k] else '\000' in
  let is_digit c = c >= '0' && c <= '9' in
  let is_ident_start c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$'
  in
  let is_ident c = is_ident_start c || is_digit c in
  let read_string quote =
    incr pos;
    let buf = Buffer.create 32 in
    let rec go () =
      if !pos >= n then error "unterminated string";
      let c = src.[!pos] in
      if c = quote then incr pos
      else if c = '\\' then begin
        incr pos;
        if !pos >= n then error "unterminated escape";
        (match src.[!pos] with
         | 'n' -> Buffer.add_char buf '\n'
         | 't' -> Buffer.add_char buf '\t'
         | 'r' -> Buffer.add_char buf '\r'
         | 'b' -> Buffer.add_char buf '\b'
         | 'f' -> Buffer.add_char buf '\012'
         | '0' -> Buffer.add_char buf '\000'
         | 'u' when !pos + 4 < n ->
             let hex = String.sub src (!pos + 1) 4 in
             (match int_of_string_opt ("0x" ^ hex) with
              | Some code ->
                  Buffer.add_utf_8_uchar buf (Uchar.of_int code);
                  pos := !pos + 4
              | None -> Buffer.add_char buf 'u')
         | other -> Buffer.add_char buf other);
        incr pos;
        go ()
      end
      else begin
        Buffer.add_char buf c;
        incr pos;
        go ()
      end
    in
    go ();
    Buffer.contents buf
  in
  let read_template () =
    incr pos;
    let parts = ref [] in
    let buf = Buffer.create 32 in
    let rec go () =
      if !pos >= n then error "unterminated template literal";
      let c = src.[!pos] in
      if c = '`' then begin
        incr pos;
        parts := (Buffer.contents buf, "") :: !parts
      end
      else if c = '$' && peek_at 1 = '{' then begin
        let lit = Buffer.contents buf in
        Buffer.clear buf;
        pos := !pos + 2;
        let depth = ref 1 in
        let start = !pos in
        while !depth > 0 && !pos < n do
          (match src.[!pos] with
           | '{' -> incr depth
           | '}' -> decr depth
           | _ -> ());
          if !depth > 0 then incr pos
        done;
        if !depth <> 0 then error "unterminated template substitution";
        let expr = String.sub src start (!pos - start) in
        incr pos;
        parts := (lit, expr) :: !parts;
        go ()
      end
      else if c = '\\' && !pos + 1 < n then begin
        Buffer.add_char buf src.[!pos + 1];
        pos := !pos + 2;
        go ()
      end
      else begin
        Buffer.add_char buf c;
        incr pos;
        go ()
      end
    in
    go ();
    TTemplate (List.rev !parts)
  in
  while !pos < n do
    let c = src.[!pos] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then incr pos
    else if c = '/' && peek_at 1 = '/' then
      while !pos < n && src.[!pos] <> '\n' do
        incr pos
      done
    else if c = '/' && peek_at 1 = '*' then begin
      pos := !pos + 2;
      while !pos + 1 < n && not (src.[!pos] = '*' && src.[!pos + 1] = '/') do
        incr pos
      done;
      pos := min n (!pos + 2)
    end
    else if is_digit c || (c = '.' && is_digit (peek_at 1)) then begin
      let start = !pos in
      while
        !pos < n
        && (is_digit src.[!pos] || src.[!pos] = '.' || src.[!pos] = 'e'
           || src.[!pos] = 'E'
           || ((src.[!pos] = '+' || src.[!pos] = '-')
               && !pos > start
               && (src.[!pos - 1] = 'e' || src.[!pos - 1] = 'E')))
      do
        incr pos
      done;
      let text = String.sub src start (!pos - start) in
      match float_of_string_opt text with
      | Some v -> push (TNum v)
      | None -> error "bad number %s" text
    end
    else if c = '"' || c = '\'' then push (TStr (read_string c))
    else if c = '`' then push (read_template ())
    else if is_ident_start c then begin
      let start = !pos in
      while !pos < n && is_ident src.[!pos] do
        incr pos
      done;
      push (TIdent (String.sub src start (!pos - start)))
    end
    else begin
      let three =
        if !pos + 2 < n then String.sub src !pos 3 else ""
      in
      let two = if !pos + 1 < n then String.sub src !pos 2 else "" in
      if three = "===" || three = "!==" || three = "..." then begin
        push (TPunct three);
        pos := !pos + 3
      end
      else if
        List.mem two
          [ "??"; "?. "; "||"; "&&"; "=="; "!="; "<="; ">="; "=>"; "+=";
            "-="; "*="; "/="; "++"; "--" ]
        || two = "?."
      then begin
        push (TPunct two);
        pos := !pos + 2
      end
      else begin
        push (TPunct (String.make 1 c));
        incr pos
      end
    end
  done;
  Array.of_list (List.rev (TEof :: !toks))

type expr =
  | Lit of value
  | Var of string
  | Member of expr * string * bool (* optional *)
  | Index of expr * expr * bool
  | Call of expr * expr list
  | Unary of string * expr
  | Binary of string * expr * expr
  | Ternary of expr * expr * expr
  | Object of (string * expr) list
  | Array of expr list
  | Template of (string * expr option) list

type stmt =
  | Decl of string * expr
  | Assign of string * string * expr (* name, op, value *)
  | Return of expr option
  | If of expr * stmt list * stmt list
  | Expr_stmt of expr
  | Block of stmt list

type parser = { toks : token array; mutable i : int }

let peek p = p.toks.(p.i)
let advance p =
  let t = p.toks.(p.i) in
  if p.i < Array.length p.toks - 1 then p.i <- p.i + 1;
  t

let expect_punct p s =
  match advance p with
  | TPunct s' when s' = s -> ()
  | _ -> error "expected %s" s

let accept_punct p s =
  match peek p with
  | TPunct s' when s' = s ->
      ignore (advance p);
      true
  | _ -> false

let rec parse_expr p = parse_ternary p

and parse_ternary p =
  let cond = parse_binary p 0 in
  if accept_punct p "?" then begin
    let yes = parse_expr p in
    expect_punct p ":";
    let no = parse_expr p in
    Ternary (cond, yes, no)
  end
  else cond

and binary_ops =
  [ [ "??" ]; [ "||" ]; [ "&&" ]; [ "==="; "!=="; "=="; "!=" ];
    [ "<"; ">"; "<="; ">=" ]; [ "+"; "-" ]; [ "*"; "/"; "%" ] ]

and parse_binary p level =
  if level >= List.length binary_ops then parse_unary p
  else begin
    let rec loop left =
      match peek p with
      | TPunct op when List.mem op (List.nth binary_ops level) ->
          ignore (advance p);
          let right = parse_binary p (level + 1) in
          loop (Binary (op, left, right))
      | _ -> left
    in
    loop (parse_binary p (level + 1))
  end

and parse_unary p =
  match peek p with
  | TPunct ("!" as op) | TPunct ("-" as op) | TPunct ("+" as op) ->
      ignore (advance p);
      Unary (op, parse_unary p)
  | TIdent "typeof" ->
      ignore (advance p);
      Unary ("typeof", parse_unary p)
  | _ -> parse_postfix p

and parse_postfix p =
  let rec loop e =
    if accept_punct p "?." then begin
      if accept_punct p "[" then begin
        let idx = parse_expr p in
        expect_punct p "]";
        loop (Index (e, idx, true))
      end
      else
        match advance p with
        | TIdent name -> loop (Member (e, name, true))
        | _ -> error "expected property after ?."
    end
    else if accept_punct p "." then
      match advance p with
      | TIdent name -> loop (Member (e, name, false))
      | _ -> error "expected property after ."
    else if accept_punct p "[" then begin
      let idx = parse_expr p in
      expect_punct p "]";
      loop (Index (e, idx, false))
    end
    else if accept_punct p "(" then begin
      let rec args acc =
        if accept_punct p ")" then List.rev acc
        else begin
          let a = parse_expr p in
          if accept_punct p "," then args (a :: acc)
          else begin
            expect_punct p ")";
            List.rev (a :: acc)
          end
        end
      in
      loop (Call (e, args []))
    end
    else e
  in
  loop (parse_primary p)

and parse_primary p =
  match advance p with
  | TNum v ->
      Lit
        (if Float.is_integer v && Float.abs v < 9.007199254740992e15 then
           Message.Int (int_of_float v)
         else Message.Float v)
  | TStr s -> Lit (Message.String s)
  | TTemplate parts ->
      Template
        (List.map
           (fun (lit, src) ->
             ( lit,
               if src = "" then None
               else
                 Some
                   (parse_expr
                      { toks = lex src; i = 0 }) ))
           parts)
  | TIdent "true" -> Lit (Message.Bool true)
  | TIdent "false" -> Lit (Message.Bool false)
  | TIdent ("null" | "undefined") -> Lit Message.Null
  | TIdent name -> Var name
  | TPunct "(" ->
      let e = parse_expr p in
      expect_punct p ")";
      e
  | TPunct "[" ->
      let rec items acc =
        if accept_punct p "]" then List.rev acc
        else begin
          let item = parse_expr p in
          if accept_punct p "," then items (item :: acc)
          else begin
            expect_punct p "]";
            List.rev (item :: acc)
          end
        end
      in
      Array (items [])
  | TPunct "{" ->
      let rec fields acc =
        if accept_punct p "}" then List.rev acc
        else begin
          let key =
            match advance p with
            | TIdent name -> name
            | TStr s -> s
            | TNum v -> string_of_float v
            | _ -> error "expected object key"
          in
          let value =
            if accept_punct p ":" then parse_expr p else Var key
          in
          if accept_punct p "," then fields ((key, value) :: acc)
          else begin
            expect_punct p "}";
            List.rev ((key, value) :: acc)
          end
        end
      in
      Object (fields [])
  | _ -> error "unexpected token in expression"

let rec parse_stmts p ~top =
  match peek p with
  | TEof -> if top then [] else error "unterminated block"
  | TPunct "}" -> if top then error "unexpected }" else []
  | TPunct ";" ->
      ignore (advance p);
      parse_stmts p ~top
  | _ ->
      let stmt = parse_stmt p in
      stmt :: parse_stmts p ~top

and parse_block_or_stmt p =
  if accept_punct p "{" then begin
    let body = parse_stmts p ~top:false in
    expect_punct p "}";
    body
  end
  else [ parse_stmt p ]

and parse_stmt p =
  match peek p with
  | TIdent ("const" | "let" | "var") ->
      ignore (advance p);
      (match advance p with
       | TIdent name ->
           expect_punct p "=";
           let value = parse_expr p in
           ignore (accept_punct p ";");
           Decl (name, value)
       | _ -> error "expected variable name")
  | TIdent "return" ->
      ignore (advance p);
      (match peek p with
       | TPunct ";" | TPunct "}" | TEof ->
           ignore (accept_punct p ";");
           Return None
       | _ ->
           let value = parse_expr p in
           ignore (accept_punct p ";");
           Return (Some value))
  | TIdent "if" ->
      ignore (advance p);
      expect_punct p "(";
      let cond = parse_expr p in
      expect_punct p ")";
      let yes = parse_block_or_stmt p in
      let no =
        match peek p with
        | TIdent "else" ->
            ignore (advance p);
            parse_block_or_stmt p
        | _ -> []
      in
      If (cond, yes, no)
  | TPunct "{" -> Block (parse_block_or_stmt p)
  | TIdent name
    when (match p.toks.(min (p.i + 1) (Array.length p.toks - 1)) with
          | TPunct ("=" | "+=" | "-=" | "*=" | "/=") -> true
          | _ -> false) ->
      ignore (advance p);
      let op =
        match advance p with TPunct op -> op | _ -> error "expected ="
      in
      let value = parse_expr p in
      ignore (accept_punct p ";");
      Assign (name, op, value)
  | _ ->
      let e = parse_expr p in
      ignore (accept_punct p ";");
      Expr_stmt e

let truthy = function
  | Message.Null -> false
  | Message.Bool b -> b
  | Message.Int i -> i <> 0
  | Message.Float f -> f <> 0. && not (Float.is_nan f)
  | Message.String s -> s <> ""
  | Message.Array _ | Message.Object _ -> true

let to_number = function
  | Message.Int i -> float_of_int i
  | Message.Float f -> f
  | Message.Bool b -> if b then 1. else 0.
  | Message.Null -> 0.
  | Message.String s -> Option.value (float_of_string_opt (String.trim s)) ~default:Float.nan
  | _ -> Float.nan

let rec to_string = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f ->
      if Float.is_integer f then string_of_int (int_of_float f)
      else string_of_float f
  | Message.String s -> s
  | Message.Array items ->
      String.concat ","
        (List.map
           (function Message.Null -> "" | v -> to_string v)
           items)
  | Message.Object _ -> "[object Object]"

let num_result f =
  if Float.is_integer f && Float.abs f < 9.007199254740992e15 then
    Message.Int (int_of_float f)
  else Message.Float f

type env = (string, value) Hashtbl.t

let rec eval (env : env) = function
  | Lit v -> v
  | Var name -> (
      match Hashtbl.find_opt env name with
      | Some v -> v
      | None -> error "ReferenceError: %s is not defined" name)
  | Member (e, name, optional) -> (
      match eval env e with
      | Message.Null ->
          if optional then Message.Null
          else error "TypeError: cannot read properties of null (reading '%s')" name
      | Message.Object fields ->
          Option.value (List.assoc_opt name fields) ~default:Message.Null
      | Message.Array items when name = "length" ->
          Message.Int (List.length items)
      | Message.String s when name = "length" ->
          Message.Int (String.length s)
      | _ -> Message.Null)
  | Index (e, idx, optional) -> (
      let base = eval env e in
      match (base, eval env idx) with
      | Message.Null, _ ->
          if optional then Message.Null
          else error "TypeError: cannot read properties of null"
      | Message.Object fields, Message.String key ->
          Option.value (List.assoc_opt key fields) ~default:Message.Null
      | Message.Array items, key -> (
          match int_of_float (to_number key) with
          | i when i >= 0 && i < List.length items -> List.nth items i
          | _ -> Message.Null)
      | Message.String s, key -> (
          match int_of_float (to_number key) with
          | i when i >= 0 && i < String.length s ->
              Message.String (String.make 1 s.[i])
          | _ -> Message.Null)
      | _ -> Message.Null)
  | Unary ("!", e) -> Message.Bool (not (truthy (eval env e)))
  | Unary ("-", e) -> num_result (-. to_number (eval env e))
  | Unary ("+", e) -> num_result (to_number (eval env e))
  | Unary ("typeof", e) ->
      Message.String
        (match eval env e with
         | Message.Null -> "object"
         | Message.Bool _ -> "boolean"
         | Message.Int _ | Message.Float _ -> "number"
         | Message.String _ -> "string"
         | Message.Array _ | Message.Object _ -> "object")
  | Unary (op, _) -> error "unsupported unary %s" op
  | Binary ("??", a, b) -> (
      match eval env a with Message.Null -> eval env b | v -> v)
  | Binary ("||", a, b) ->
      let v = eval env a in
      if truthy v then v else eval env b
  | Binary ("&&", a, b) ->
      let v = eval env a in
      if truthy v then eval env b else v
  | Binary (op, a, b) ->
      let va = eval env a and vb = eval env b in
      (match op with
       | "+" -> (
           match (va, vb) with
           | Message.String _, _ | _, Message.String _ ->
               Message.String (to_string va ^ to_string vb)
           | _ -> num_result (to_number va +. to_number vb))
       | "-" -> num_result (to_number va -. to_number vb)
       | "*" -> num_result (to_number va *. to_number vb)
       | "/" -> num_result (to_number va /. to_number vb)
       | "%" -> num_result (Float.rem (to_number va) (to_number vb))
       | "===" | "==" -> Message.Bool (va = vb)
       | "!==" | "!=" -> Message.Bool (va <> vb)
       | "<" -> Message.Bool (to_number va < to_number vb)
       | ">" -> Message.Bool (to_number va > to_number vb)
       | "<=" -> Message.Bool (to_number va <= to_number vb)
       | ">=" -> Message.Bool (to_number va >= to_number vb)
       | _ -> error "unsupported operator %s" op)
  | Ternary (cond, yes, no) ->
      if truthy (eval env cond) then eval env yes else eval env no
  | Object fields ->
      Message.Object (List.map (fun (k, e) -> (k, eval env e)) fields)
  | Array items -> Message.Array (List.map (eval env) items)
  | Template parts ->
      Message.String
        (String.concat ""
           (List.map
              (fun (lit, e) ->
                lit
                ^ match e with
                  | None -> ""
                  | Some e -> to_string (eval env e))
              parts))
  | Call (callee, args) -> eval_call env callee args

and eval_call env callee args =
  let argv = List.map (eval env) args in
  let num i =
    match List.nth_opt argv i with
    | Some v -> to_number v
    | None -> Float.nan
  in
  match callee with
  | Member (Var "Math", name, _) ->
      num_result
        (match name with
         | "max" -> List.fold_left max Float.neg_infinity (List.map to_number argv)
         | "min" -> List.fold_left min Float.infinity (List.map to_number argv)
         | "floor" -> Float.floor (num 0)
         | "ceil" -> Float.ceil (num 0)
         | "round" -> Float.round (num 0)
         | "abs" -> Float.abs (num 0)
         | _ -> error "Math.%s is not supported in automation code" name)
  | Member (Var "JSON", "stringify", _) ->
      Message.String
        (match argv with
         | v :: _ -> Json.to_string (json_of_value v)
         | [] -> "undefined")
  | Member (Var "JSON", "parse", _) -> (
      match argv with
      | Message.String s :: _ -> (
          match Json.parse s with
          | Ok json -> value_of_json json
          | Error e -> error "JSON.parse: %s" e.Json.message)
      | _ -> error "JSON.parse expects a string")
  | Var "String" ->
      Message.String (match argv with v :: _ -> to_string v | [] -> "")
  | Var "Number" -> num_result (num 0)
  | Var "Boolean" ->
      Message.Bool (match argv with v :: _ -> truthy v | [] -> false)
  | _ ->
      error
        "function calls are not supported in automation code (only \
         Math/JSON/String/Number/Boolean)"

and json_of_value = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (string_of_float f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_value items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_value v)) fields)

and value_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number n -> (
      match int_of_string_opt n with
      | Some i -> Message.Int i
      | None -> Message.Float (Option.value (float_of_string_opt n) ~default:0.))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map value_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, value_of_json v)) fields)

exception Return_value of value

let rec exec env = function
  | [] -> ()
  | Decl (name, e) :: rest ->
      Hashtbl.replace env name (eval env e);
      exec env rest
  | Assign (name, op, e) :: rest ->
      let value =
        if op = "=" then eval env e
        else
          let current =
            Option.value (Hashtbl.find_opt env name) ~default:Message.Null
          in
          eval env
            (Binary (String.sub op 0 1, Lit current, e))
      in
      Hashtbl.replace env name value;
      exec env rest
  | Return e :: _ ->
      raise
        (Return_value
           (match e with Some e -> eval env e | None -> Message.Null))
  | If (cond, yes, no) :: rest ->
      exec env (if truthy (eval env cond) then yes else no);
      exec env rest
  | Expr_stmt e :: rest ->
      ignore (eval env e);
      exec env rest
  | Block body :: rest ->
      exec env body;
      exec env rest

(* [input] is bound as the [input] variable, matching the
   automation code contract. *)
let eval_program ~input (code : string) : (value, string) result =
  try
    let parser = { toks = lex code; i = 0 } in
    let stmts = parse_stmts parser ~top:true in
    let env = Hashtbl.create 16 in
    Hashtbl.replace env "input" input;
    (try
       exec env stmts;
       Ok Message.Null
     with Return_value v -> Ok v)
  with
  | Js_error message -> Error message
  | Stack_overflow -> Error "automation code: stack overflow"
