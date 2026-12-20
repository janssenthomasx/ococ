(* Oracle for the provider_openai differential: compiles the real
   lib/provider_openai.ml (plus real json/message/provider_error/
   stream/ai_tool_stream/ai_freeform/mime and verbatim-slice stubs
   for ai_core/turn) and prints canonical result lines that the
   SLA harness mirrors case by case. *)

module P = Provider_openai
module M = Message
module CP = Ai_core.Cache_policy

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c >= 127 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let case name = print_endline ("CASE " ^ name)
let line s = print_endline s
let opt_s = function None -> "-" | Some s -> esc s
let opt_i = function None -> "-" | Some i -> string_of_int i
let opt_b = function None -> "-" | Some b -> if b then "1" else "0"
let fbits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let opt_f = function None -> "-" | Some f -> fbits f
let j = P.json_to_string
let jj = Json.to_string

let raised f =
  try f ()
  with
  | Failure m -> "raised " ^ esc m
  | Ai_core.Media.Invalid m -> "raised-media " ^ esc m

let render_http = function
  | None -> "-"
  | Some (h : Provider_error.http_context) ->
      esc h.url ^ "|" ^ string_of_int h.status ^ "|"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) h.headers)

let render_error (e : P.error) =
  Printf.sprintf
    "msg=%s problem=%s status=%s code=%s retry=%s body=%s http=%s cause=%s"
    (esc e.message) (esc e.problem) (opt_i e.status) (opt_s e.code)
    (opt_i e.retry_after_ms) (opt_s e.body) (render_http e.http)
    (opt_s e.cause)

let render_usage (u : Turn.usage) =
  Printf.sprintf
    "ctx=%s in=%s out=%s noncached=%s cread=%s cwrite=%s reasoning=%s \
     total=%s cost=%s source=%s"
    (opt_f u.contextTokens) (opt_f u.inputTokens) (opt_f u.outputTokens)
    (opt_f u.nonCachedInputTokens) (opt_f u.cacheReadInputTokens)
    (opt_f u.cacheWriteInputTokens) (opt_f u.reasoningTokens)
    (opt_f u.totalTokens) (opt_f u.cost_usd) (opt_s u.cost_source)

let render_finish (f : Turn.finish_details) =
  Printf.sprintf "reason=%s detail=%s raw=%s"
    (Turn.finish_reason_to_string f.reason) (opt_s f.detail) (opt_s f.raw)

let render_native = function
  | None -> "-"
  | Some fields -> j (M.Object fields)

let render_event = function
  | Turn.Step_start { index } -> "step-start " ^ string_of_int index
  | Turn.Text_start { id; native } ->
      "text-start id=" ^ esc id ^ " native=" ^ render_native native
  | Turn.Text_delta { id; text; native } ->
      "text-delta id=" ^ esc id ^ " text=" ^ esc text ^ " native="
      ^ render_native native
  | Turn.Text_end { id; text; native } ->
      "text-end id=" ^ esc id ^ " text=" ^ opt_s text ^ " native="
      ^ render_native native
  | Turn.Reasoning_start { id; native } ->
      "reasoning-start id=" ^ esc id ^ " native=" ^ render_native native
  | Turn.Reasoning_delta { id; text; native } ->
      "reasoning-delta id=" ^ esc id ^ " text=" ^ esc text ^ " native="
      ^ render_native native
  | Turn.Reasoning_end { id; text; native } ->
      "reasoning-end id=" ^ esc id ^ " text=" ^ opt_s text ^ " native="
      ^ render_native native
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native } ->
      Printf.sprintf "tool-input-start id=%s name=%s ns=%s exec=%s native=%s"
        (esc id) (esc name) (opt_s namespace) (opt_b providerExecuted)
        (render_native native)
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      Printf.sprintf "tool-input-delta id=%s name=%s ns=%s text=%s" (esc id)
        (esc name) (opt_s namespace) (esc text)
  | Turn.Tool_input_end { id; name; namespace; native } ->
      Printf.sprintf "tool-input-end id=%s name=%s ns=%s native=%s" (esc id)
        (esc name) (opt_s namespace) (render_native native)
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      Printf.sprintf "tool-input-error id=%s name=%s ns=%s raw=%s" (esc id)
        (esc name) (opt_s namespace) (esc raw)
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      Printf.sprintf "tool-call id=%s name=%s ns=%s input=%s exec=%s native=%s"
        (esc id) (esc name) (opt_s namespace) (j input)
        (opt_b providerExecuted) (render_native native)
  | Turn.Tool_result { id; name; namespace; result; providerExecuted; native; metadata } ->
      Printf.sprintf "tool-result id=%s name=%s ns=%s result=%s exec=%s native=%s meta=%s"
        (esc id) (esc name) (opt_s namespace) (j result)
        (opt_b providerExecuted) (render_native native) (render_native metadata)
  | Turn.Tool_progress { id; metadata } ->
      "tool-progress id=" ^ esc id ^ " meta=" ^ j (M.Object metadata)
  | Turn.Step_finish { index; finish; usage; native } ->
      Printf.sprintf "step-finish index=%d finish=[%s] usage=[%s] native=%s"
        index (render_finish finish)
        (match usage with None -> "-" | Some u -> render_usage u)
        (render_native native)
  | Turn.Finish { finish; usage; native } ->
      Printf.sprintf "finish [%s] usage=[%s] native=%s" (render_finish finish)
        (match usage with None -> "-" | Some u -> render_usage u)
        (render_native native)
  | Turn.Compaction { provider; id; representation } ->
      Printf.sprintf "compaction provider=%s id=%s repr=%s" (esc provider)
        (opt_s id)
        (match representation with
         | Turn.Encrypted s -> "enc:" ^ esc s
         | Turn.Summary s -> "sum:" ^ opt_s s)
  | Turn.Raw json -> "raw " ^ j json

let render_result = function
  | Ok events ->
      "ok [" ^ String.concat " ; " (List.map render_event events) ^ "]"
  | Error e -> "err " ^ render_error e

let render_hint (h : CP.hint) = "ttl=" ^ opt_s h.ttl

let render_manual (m : CP.manual) =
  let tools =
    String.concat ","
      (List.map (fun (i, h) -> string_of_int i ^ ":" ^ render_hint h) m.tool_hints)
  in
  let system =
    String.concat ","
      (List.map (fun (i, h) -> string_of_int i ^ ":" ^ render_hint h) m.system_hints)
  in
  let messages =
    String.concat ","
      (List.map
         (fun ((i, p), h) ->
           string_of_int i ^ "." ^ string_of_int p ^ ":" ^ render_hint h)
         m.message_hints)
  in
  Printf.sprintf "tools=[%s] system=[%s] messages=[%s]" tools system messages

let render_explicit = function
  | CP.No_explicit -> "none"
  | CP.Explicit_all -> "all"
  | CP.Explicit_targets { targets; max_breakpoints } ->
      "targets[" ^ String.concat "," targets ^ "] cap=" ^ opt_i max_breakpoints

let render_policy = function
  | None -> "-"
  | Some CP.Auto -> "auto"
  | Some CP.None_policy -> "none-policy"
  | Some (CP.Object o) ->
      Printf.sprintf "object tools=%s system=%s messages=%s ttl=%s"
        (opt_b o.tools) (opt_b o.system)
        (match o.messages with
         | None -> "-"
         | Some None -> "none"
         | Some (Some CP.Latest_user_message) -> "latest-user"
         | Some (Some CP.Latest_assistant) -> "latest-assistant"
         | Some (Some (CP.Tail n)) -> "tail" ^ string_of_int n)
        (opt_s o.ttl)

(* ---- builders ---- *)

let obj fields = M.Object fields
let str s = M.String s
let int i = M.Int i
let flt f = M.Float f
let fltb bits = M.Float (Int64.float_of_bits bits)
let arr items = M.Array items
let txt s = Ai_core.Content_part.Text s

let media_part asset filename =
  Ai_core.Content_part.Media { asset; filename; native = None }

let bytes_asset data media_type =
  { Ai_core.Media.source = Ai_core.Media.Bytes { data; media_type }; media_type }

let b64_asset data media_type =
  { Ai_core.Media.source = Ai_core.Media.Base64 { data; media_type }; media_type }

let url_asset url media_type =
  {
    Ai_core.Media.source =
      Ai_core.Media.Url { url; media_type = Some media_type; expires_at = None };
    media_type;
  }

let ref_asset provider id media_type =
  {
    Ai_core.Media.source =
      Ai_core.Media.Ref { provider; id; media_type = Some media_type };
    media_type;
  }

let call id name input : P.tool_call = { id; name; input; native = None }

let calln id name input native : P.tool_call = { id; name; input; native }

let asst text reasoning tool_calls : P.message =
  P.Assistant { text; reasoning; reasoning_parts = []; tool_calls }

let tool name schema : P.tool = P.make_tool ~name ~description:("desc " ^ name) ~input_schema:schema ()

let tool_ff name schema format : P.tool =
  P.make_tool ~name ~description:("desc " ^ name) ~input_schema:schema ~freeform:format ()

let schema_obj props required =
  obj
    [
      ("type", str "object");
      ("properties", obj props);
      ("required", arr (List.map str required));
    ]

let req ?(provider = "openai") ?(model = "gpt-x") messages : P.request =
  P.default_request ~provider ~model messages

let with_tools tools (r : P.request) : P.request = { r with tools }

let hint ttl : CP.hint = { ttl }

let manual ?(tools = []) ?(system = []) ?(messages = []) () : CP.manual =
  { tool_hints = tools; system_hints = system; message_hints = messages }

let render_request (r : P.request) =
  Printf.sprintf
    "provider=%s base_url=%s model=%s nmsg=%d ntools=%d choice=%s \
     max_tokens=%s temp=%s top_p=%s freq=%s pres=%s seed=%s stop=%s \
     effort=%s stream_usage=%b store=%s pck=%s tier=%s parallel=%s \
     metadata=%s safety=%s verbosity=%s cache=%s explicit=%s manual=[%s] \
     marker_writer=%s ff_formats=[%s] groq=%b rformat=%s incl_reasoning=%s user=%s"
    (esc r.provider) (esc r.base_url) (esc r.model)
    (List.length r.messages) (List.length r.tools)
    (match r.tool_choice with
     | None -> "-"
     | Some P.Auto -> "auto"
     | Some P.None_choice -> "none"
     | Some P.Required -> "required"
     | Some (P.Function n) -> "fn:" ^ esc n)
    (opt_i r.max_tokens) (opt_f r.temperature) (opt_f r.top_p)
    (opt_f r.frequency_penalty) (opt_f r.presence_penalty) (opt_i r.seed)
    (match r.stop with
     | None -> "-"
     | Some ss -> "[" ^ String.concat "," (List.map esc ss) ^ "]")
    (opt_s r.reasoning_effort) r.stream_usage (opt_b r.store)
    (opt_s r.prompt_cache_key) (opt_s r.service_tier)
    (opt_b r.parallel_tool_calls)
    (match r.metadata with
     | None -> "-"
     | Some ps ->
         "[" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) ps) ^ "]")
    (opt_s r.safety_identifier) (opt_s r.verbosity) (render_policy r.cache)
    (match r.cache_explicit with None -> "-" | Some e -> render_explicit e)
    (render_manual r.cache_manual) (opt_b r.cache_marker_writer)
    (String.concat "," r.freeform_formats) r.groq (opt_s r.reasoning_format)
    (opt_b r.include_reasoning) (opt_s r.user)

(* ---- cases ---- *)

let () =
  case "consts";
  line (P.adapter ^ " " ^ P.default_base_url ^ " " ^ P.path);
  case "make_tool-default_request";
  let t1 = P.make_tool ~name:"f" ~description:"d" ~input_schema:(obj []) () in
  line
    (Printf.sprintf "tool name=%s desc=%s schema=%s async=%s native=%s ff=%s"
       t1.name t1.description (j t1.input_schema) (opt_b t1.async_)
       (match t1.native with None -> "-" | Some v -> j v)
       (match t1.freeform with None -> "-" | Some _ -> "some"));
  let t2 =
    P.make_tool ~name:"g" ~description:"" ~input_schema:(obj [ ("a", int 1) ])
      ~async_:true ~native:(obj [ ("openai", obj []) ])
      ~freeform:(Ai_freeform.Lark { grammar = "g"; field = Some "code" }) ()
  in
  line
    (Printf.sprintf "tool2 async=%s native=%s ff=%s" (opt_b t2.async_)
       (match t2.native with None -> "-" | Some v -> j v)
       (match t2.freeform with
        | Some (Ai_freeform.Text f) -> "text:" ^ opt_s f
        | Some (Ai_freeform.Lark { grammar; field }) -> "lark:" ^ esc grammar ^ ":" ^ opt_s field
        | Some (Ai_freeform.Regex { pattern; field }) -> "regex:" ^ esc pattern ^ ":" ^ opt_s field
        | None -> "-"));
  line (render_request (req [ P.User "hi" ]));
  line (render_request (req ~provider:"groq" ~model:"llama" []));

  case "obj-str-opt_field";
  line (j (P.obj [ ("a", P.str "x") ]));
  line (j (P.obj (P.opt_field "b" None [ ("a", int 1) ])));
  line (j (P.obj (P.opt_field "b" (Some (int 2)) [ ("a", int 1) ])));
  line (j (P.obj (P.opt_field "a" (Some (int 9)) [ ("a", int 1) ])));

  case "json_to_string";
  let floats =
    [
      0.0; -0.0; 1.0; -1.0; 1.5; -1.5; 0.1; 0.5; 2.5; 100.0; 3.0;
      1e20; 1e21; 1e-5; 0.0001; 0.00001; 123456.789; 1234567.0; 999999.5;
      9999999.5; 9007199254740992.0; 4503599627370496.0; 1e30; 1e15; 1e7;
      2.5e-10; 123.456e7; 0.30000000000000004; 6.02e23; 1.5e300; 5e-324;
      1e-320; 2.2250738585072014e-308; 1.7976931348623157e308;
      4611686018427387904.0; 4611686018427386880.0; -4611686018427387904.0;
      123456789.123456789; 0.5e-7; 9.999999e5; 9.9999999e5; 1e6; 1e-4;
      1e-7; 1234567890123456789.0; 0.000123456; 7.0; 0.25; 0.125;
    ]
  in
  List.iter (fun f -> line (fbits f ^ " -> " ^ j (flt f))) floats;
  let float_bits_cases =
    [
      0x7ff0000000000000L; 0xfff0000000000000L; 0x7ff8000000000000L;
      0xfff8000000000000L; 0x7ff4000000000000L; 0x0000000000000001L;
      0x8000000000000001L; 0x000fffffffffffffL; 0x0010000000000000L;
      0x3ff0000000000000L; 0xbff0000000000000L; 0x4340000000000000L;
      0x43e0000000000000L; 0x43dfffffffffffffL; 0xc3e0000000000000L;
    ]
  in
  List.iter
    (fun b -> line (Printf.sprintf "%016Lx -> %s" b (j (fltb b))))
    float_bits_cases;
  line (j (int 0));
  line (j (int (-1)));
  line (j (int max_int));
  line (j (int min_int));
  line (j (M.Bool true));
  line (j (M.Bool false));
  line (j M.Null);
  line (j (str ""));
  line (j (str "a\"b\\c\nd\re\tf\bg\012h\x01i\x1fj\x7fk"));
  line (j (str "\xc3\xa9\xe2\x82\xac\x80\xff"));
  line (j (arr []));
  line (j (obj []));
  line (j (arr [ int 1; flt 2.5; str "x"; M.Null; M.Bool false ]));
  line (j (obj [ ("a", int 1); ("a", int 2); ("b", arr [ obj [ ("c", flt 0.5) ] ]) ]));
  line (j (obj [ ("k\x01y", str "v") ]));
  line (j (arr [ arr [ arr [ int 42 ] ] ]));

  case "field-accessors";
  let doc =
    obj
      [
        ("s", str "v"); ("i", int 7); ("f", flt 2.5); ("b", M.Bool true);
        ("n", M.Null); ("a", arr [ int 1 ]); ("o", obj [ ("x", int 1) ]);
        ("dup", int 1); ("dup", int 2);
      ]
  in
  let show name =
    line
      (Printf.sprintf "%s field=%s string=%s float=%s int=%s" name
         (match P.field name doc with None -> "-" | Some v -> j v)
         (opt_s (P.string_field name doc))
         (opt_f (P.float_field name doc))
         (opt_i (P.int_field name doc)))
  in
  List.iter show [ "s"; "i"; "f"; "b"; "n"; "a"; "o"; "dup"; "missing" ];
  line (Printf.sprintf "nonobj field=%s" (match P.field "s" (arr []) with None -> "-" | Some v -> j v));
  line (Printf.sprintf "nonobj string=%s" (opt_s (P.string_field "s" (str "x"))));
  let int_floats =
    [
      1e30; -1e30; 3.99; -3.99; 0.5; -0.5; 1e18; -1e18;
      4611686018427387904.0; 4611686018427386880.0; -4611686018427387904.0;
      -4611686018427386880.0; 9223372036854775808.0; -9223372036854775808.0;
      18446744073709551616.0; 0.0; -0.0; 2147483647.0; 4294967296.0;
      9007199254740992.0; 1e15; 123456789.9; -123456789.9;
    ]
  in
  List.iter
    (fun f ->
      line
        (Printf.sprintf "int_field %s -> %s" (fbits f)
           (opt_i (P.int_field "x" (obj [ ("x", flt f) ])))))
    int_floats;
  List.iter
    (fun b ->
      line
        (Printf.sprintf "int_field bits %016Lx -> %s" b
           (opt_i (P.int_field "x" (obj [ ("x", fltb b) ])))))
    float_bits_cases;
  List.iter
    (fun i ->
      line
        (Printf.sprintf "float_field int %d -> %s" i
           (opt_f (P.float_field "x" (obj [ ("x", int i) ])))))
    [ 0; 1; -1; max_int; min_int; 9007199254740993; -9007199254740993 ];

  case "json_of_message";
  let jm v = line (jj (P.json_of_message v)) in
  jm M.Null;
  jm (M.Bool true);
  jm (int 42);
  jm (int min_int);
  List.iter (fun f -> jm (flt f)) [ 0.0; -0.0; 1.5; 0.1; 1e20; 1e-5; 123456.789 ];
  List.iter (fun b -> jm (fltb b)) float_bits_cases;
  jm (str "x");
  jm (arr [ int 1; flt 2.5 ]);
  jm (obj [ ("a", flt 1e21); ("b", arr [ str "y" ]) ]);

  case "message_of_json";
  let mj v = line (j (P.message_of_json v)) in
  mj Json.Null;
  mj (Json.Bool false);
  mj (Json.String "s");
  mj (Json.Array [ Json.Number "1"; Json.String "x" ]);
  mj (Json.Object [ ("a", Json.Number "2.5"); ("b", Json.Null) ]);
  let numbers =
    [
      "0"; "-0"; "+5"; "5"; "-5"; "0123"; "00"; "0x10"; "0X1f"; "0x1F";
      "0o17"; "0O777"; "0b101"; "0B11"; "1_000"; "0x_1f"; "0x1_f"; "1__0";
      "10_"; "_10"; "0x"; "0b2"; "0o8"; "4611686018427387903";
      "4611686018427387904"; "-4611686018427387904"; "-4611686018427387905";
      "9223372036854775807"; "-9223372036854775808"; "99999999999999999999999";
      "1e3"; "1E3"; "1.5"; "-1.5"; "1e400"; "-1e400"; "1e-400"; "1e-320";
      "0x1.8p1"; "0x1p-2"; "0x1.fffffffffffffp1023"; "inf"; "-inf"; "+inf";
      "infinity"; "Infinity"; "INF"; "nan"; "-nan"; "NaN"; "1_0.5"; "1.5_5";
      "1e1_0"; "1_e3"; " 5"; "5 "; ""; "-"; "+"; "."; "5."; ".5"; "1e";
      "1e+"; "1e-"; "00.5"; "0.5e2x"; "1a"; "0xx1"; "--5"; "+-5"; "0b";
      "0o"; "5e-324"; "2.5e-324"; "1.7976931348623159e308"; "1e309";
      "0x1p1024"; "0x1p-1075"; "0x0.0000000000001p-1022"; "3.141592653589793";
      "1_000_000"; "0b1_0"; "0o1_7"; "1.5e+3"; "1.5E-3"; "000123"; "-0x10";
      "+0b11"; "-0o17"; "1e06"; "0e0"; "-0e0"; "0.0"; "-0.0";
    ]
  in
  List.iter (fun n -> line (esc n ^ " -> " ^ j (P.message_of_json (Json.Number n)))) numbers;

  case "native_header";
  let nh v =
    line (match P.native_header v with None -> "-" | Some h -> jj h)
  in
  nh None;
  nh (Some []);
  nh (Some [ ("openai", obj [ ("header", str "h1") ]) ]);
  nh (Some [ ("a", obj [ ("x", int 1) ]); ("b", obj [ ("header", str "h2") ]) ]);
  nh (Some [ ("a", obj [ ("header", int 3) ]); ("b", obj [ ("header", str "h3") ]) ]);
  nh (Some [ ("a", str "notobj"); ("b", obj [ ("header", str "h4") ]) ]);
  nh (Some [ ("a", obj [ ("header", str "first") ]); ("b", obj [ ("header", str "second") ]) ]);
  nh (Some [ ("a", obj [ ("header", M.Null) ]) ]);

  case "custom_tools";
  let show_custom label tools formats =
    let cs = P.custom_tools tools formats in
    line
      (label ^ " ["
      ^ String.concat ","
          (List.map
             (fun (name, (c : Ai_freeform.custom)) ->
               name ^ ":" ^ c.field ^ ":"
               ^ (match Ai_freeform.grammar c with
                  | Some (syntax, def) -> syntax ^ "(" ^ esc def ^ ")"
                  | None -> "text"))
             cs)
      ^ "]")
  in
  let schema_text = schema_obj [ ("input", obj [ ("type", str "string") ]) ] [ "input" ] in
  let schema_code = schema_obj [ ("code", obj [ ("type", str "string") ]) ] [ "code" ] in
  let schema_two =
    schema_obj
      [
        ("code", obj [ ("type", str "string") ]);
        ("lang", obj [ ("type", str "string"); ("enum", arr [ str "py"; str "js" ]) ]);
      ]
      [ "code" ]
  in
  let schema_two_bad =
    schema_obj
      [
        ("code", obj [ ("type", str "string") ]);
        ("opts", obj [ ("type", str "object") ]);
      ]
      [ "code" ]
  in
  show_custom "text-format" [ tool_ff "a" schema_text (Ai_freeform.Text None) ] [ "text" ];
  show_custom "text-noformat" [ tool_ff "a" schema_text (Ai_freeform.Text None) ] [];
  show_custom "text-field" [ tool_ff "a" schema_code (Ai_freeform.Text (Some "code")) ] [ "text" ];
  show_custom "lark" [ tool_ff "a" schema_code (Ai_freeform.Lark { grammar = "start: /.+/"; field = None }) ] [ "lark" ];
  show_custom "lark-as-text-only" [ tool_ff "a" schema_code (Ai_freeform.Lark { grammar = "g"; field = None }) ] [ "text" ];
  show_custom "regex" [ tool_ff "a" schema_code (Ai_freeform.Regex { pattern = "[a-z]+"; field = Some "code" }) ] [ "regex" ];
  show_custom "no-freeform" [ tool "a" schema_text ] [ "text" ];
  show_custom "native-tool"
    [ P.make_tool ~name:"a" ~description:"d" ~input_schema:schema_text ~native:(obj []) ~freeform:(Ai_freeform.Text None) () ]
    [ "text" ];
  show_custom "two-props-lark" [ tool_ff "a" schema_two (Ai_freeform.Lark { grammar = "g"; field = Some "code" }) ] [ "lark" ];
  show_custom "two-props-text" [ tool_ff "a" schema_two (Ai_freeform.Text (Some "code")) ] [ "text" ];
  show_custom "two-props-text-larkfmt" [ tool_ff "a" schema_two (Ai_freeform.Text (Some "code")) ] [ "text"; "lark" ];
  show_custom "two-props-bad" [ tool_ff "a" schema_two_bad (Ai_freeform.Text (Some "code")) ] [ "text"; "lark" ];
  show_custom "mixed"
    [
      tool_ff "a" schema_text (Ai_freeform.Text None);
      tool "b" schema_text;
      tool_ff "c" schema_code (Ai_freeform.Regex { pattern = "p"; field = None });
    ]
    [ "text"; "regex" ];
  show_custom "schema-noprops" [ tool_ff "a" (obj [ ("type", str "object") ]) (Ai_freeform.Text None) ] [ "text" ];
  show_custom "schema-notobj" [ tool_ff "a" (str "x") (Ai_freeform.Text None) ] [ "text" ];

  case "audio_format";
  List.iter
    (fun mt -> line (esc mt ^ " -> " ^ P.audio_format mt))
    [
      "audio/mpeg"; "audio/x-wav"; "audio/wave"; "audio/vnd.wave";
      "audio/ogg"; "audio/mp3"; "audio/x-mpeg"; "audio/x-"; "audio/";
      "mpeg"; "a/b/c"; "x-mp3"; "audio/X-MPEG"; "audio/MPEG"; "";
      "/mpeg"; "audio/mpeg/extra"; "audio/x-x-wav"; "audio/wav";
    ];

  case "lower_media_part";
  let lm label asset filename =
    line (label ^ " " ^ raised (fun () -> j (P.lower_media_part asset filename)))
  in
  lm "audio-bytes" (bytes_asset "abc" "audio/mpeg") None;
  lm "audio-bytes4" (bytes_asset "abcd" "audio/wav") None;
  lm "audio-bytes5" (bytes_asset "abcde" "audio/ogg") None;
  lm "audio-empty" (bytes_asset "" "audio/mpeg") None;
  lm "audio-allbytes"
    (bytes_asset (String.init 256 Char.chr) "audio/x-wav") None;
  lm "audio-b64" (b64_asset "aGVsbG8=" "audio/mpeg") None;
  lm "audio-url" (url_asset "https://x/y.mp3" "audio/mpeg") None;
  lm "audio-ref" (ref_asset "prov" "id1" "audio/mpeg") None;
  lm "pdf-bytes" (bytes_asset "%PDF" "application/pdf") None;
  lm "pdf-name" (bytes_asset "%PDF" "application/pdf") (Some "doc.pdf");
  lm "pdf-b64" (b64_asset "JVBERg==" "application/pdf") (Some "a b.pdf");
  lm "pdf-url" (url_asset "https://x/y.pdf" "application/pdf") None;
  lm "video-url" (url_asset "https://x/v.mp4" "video/mp4") None;
  lm "video-bytes" (bytes_asset "vid" "video/mp4") None;
  lm "video-ref" (ref_asset "p" "i" "video/webm") None;
  lm "image-url" (url_asset "https://x/i.png" "image/png") None;
  lm "image-bytes" (bytes_asset "\x89PNG" "image/png") None;
  lm "image-b64" (b64_asset "iVBORw==" "image/jpeg") None;
  lm "image-ref" (ref_asset "p" "i" "image/gif") None;
  lm "unsupported-text" (bytes_asset "hi" "text/plain") None;
  lm "unsupported-zip" (bytes_asset "hi" "application/zip") None;
  lm "image-params" (bytes_asset "x" "image/png; charset=binary") None;
  lm "image-upper" (bytes_asset "x" "IMAGE/PNG") None;
  lm "audio-params" (bytes_asset "x" "audio/mpeg; codecs=mp3") None;
  lm "pdf-params" (bytes_asset "x" "application/pdf; version=1.7") None;
  lm "empty-mt" (bytes_asset "x" "") None;
  lm "no-slash" (bytes_asset "x" "imagepng") None;
  lm "image-slash-only" (bytes_asset "x" "image/") None;
  lm "audio-uppercase-sub" (bytes_asset "x" "Audio/MPEG") None;

  case "lower_user_content";
  let luc label marker parts =
    line (label ^ " " ^ raised (fun () -> j (P.lower_user_content marker parts)))
  in
  let marker = Some (obj [ ("type", str "ephemeral") ]) in
  let marker_ttl = Some (obj [ ("type", str "ephemeral"); ("ttl", str "1h") ]) in
  luc "empty" None [];
  luc "empty-marker" marker [];
  luc "text1" None [ txt "hello" ];
  luc "text2" None [ txt "a"; txt "b" ];
  luc "text-marker" marker [ txt "a"; txt "b" ];
  luc "text-marker-ttl" marker_ttl [ txt "a" ];
  luc "media-only" None [ media_part (bytes_asset "x" "image/png") None ];
  luc "media-only-marker" marker [ media_part (bytes_asset "x" "image/png") None ];
  luc "media-text-marker" marker
    [ media_part (bytes_asset "x" "image/png") None; txt "t1"; txt "t2" ];
  luc "text-media" None
    [ txt "t"; media_part (url_asset "https://x/i.png" "image/png") None ];
  luc "media-raised" None [ media_part (bytes_asset "x" "text/plain") None ];
  luc "text-empty-str" None [ txt "" ];
  luc "text-empty-marker" marker [ txt "" ];

  case "wrap_system_update";
  List.iter
    (fun s -> line (esc (P.wrap_system_update s)))
    [ "plain"; "a & b <c> d"; ""; "&amp;"; "<<>>&&"; "\xc3\xa9 <\xc3\xa9>" ];

  case "lower_message";
  let lm2 label ?(custom = []) ?(groq = false) msg =
    line (label ^ " " ^ raised (fun () -> j (P.lower_message ~custom ~groq msg)))
  in
  lm2 "system" (P.System "sys");
  lm2 "system-update" (P.System_update "upd & <x>");
  lm2 "user" (P.User "hi");
  lm2 "user-empty" (P.User "");
  lm2 "asst-text" (asst "hello" None []);
  lm2 "asst-empty-nocalls" (asst "" None []);
  lm2 "asst-empty-calls" (asst "" None [ call "c1" "f" (obj [ ("a", int 1) ]) ]);
  lm2 "asst-text-calls" (asst "t" None [ call "c1" "f" (obj []) ]);
  lm2 "asst-reasoning" (asst "t" (Some "think") []);
  lm2 "asst-reasoning-groq" ~groq:true (asst "t" (Some "think") []);
  lm2 "asst-reasoning-empty" (asst "t" (Some "") []);
  lm2 "asst-call-inputs"
    (asst "" None
       [
         call "c1" "f" (obj [ ("n", flt 1.5); ("s", str "x") ]);
         call "c2" "g" (arr [ int 1; int 2 ]);
         call "c3" "h" (str "raw");
         call "c4" "i" M.Null;
         call "c5" "j" (flt 2.0);
       ]);
  lm2 "user-content" (P.User_content [ txt "a"; txt "b" ]);
  lm2 "user-content-media"
    (P.User_content [ txt "a"; media_part (bytes_asset "x" "image/png") None ]);
  lm2 "asst-content" (P.Assistant_content [ txt "a"; txt "b" ]);
  lm2 "asst-content-empty" (P.Assistant_content []);
  lm2 "asst-content-media"
    (P.Assistant_content [ media_part (bytes_asset "x" "image/png") None ]);
  lm2 "asst-compaction"
    (P.Assistant_compaction
       { provider = "openai"; id = Some "i"; encrypted = Some "e"; text = None });
  lm2 "effort" (P.Effort_update (Some "high"));
  lm2 "effort-none" (P.Effort_update None);
  lm2 "tool-result" (P.Tool_result { id = "c1"; content = "done" });
  lm2 "tool-result-content"
    (P.Tool_result_content { id = "c1"; content = [ txt "a"; txt "b" ] });
  lm2 "tool-result-content-media"
    (P.Tool_result_content
       {
         id = "c1";
         content = [ txt "a"; media_part (bytes_asset "x" "image/png") None; txt "b" ];
       });
  lm2 "tool-result-content-empty" (P.Tool_result_content { id = "c1"; content = [] });
  lm2 "tool-result-content-mediaonly"
    (P.Tool_result_content
       { id = "c1"; content = [ media_part (bytes_asset "x" "image/png") None ] });
  (* custom tool call replay *)
  let custom_text =
    P.custom_tools [ tool_ff "cf" schema_text (Ai_freeform.Text None) ] [ "text" ]
  in
  let custom_opts =
    P.custom_tools
      [ tool_ff "cf" schema_two (Ai_freeform.Text (Some "code")) ]
      [ "text"; "lark" ]
  in
  lm2 "asst-custom-call" ~custom:custom_text
    (asst "" None [ call "c1" "cf" (obj [ ("input", str "raw text") ]) ]);
  lm2 "asst-custom-call-nonstring" ~custom:custom_text
    (asst "" None [ call "c1" "cf" (obj [ ("input", int 3) ]) ]);
  lm2 "asst-custom-call-null" ~custom:custom_text (asst "" None [ call "c1" "cf" M.Null ]);
  lm2 "asst-custom-call-arr" ~custom:custom_text
    (asst "" None [ call "c1" "cf" (arr [ int 1 ]) ]);
  lm2 "asst-custom-opts" ~custom:custom_opts
    (asst "" None
       [ call "c1" "cf" (obj [ ("code", str "print(1)"); ("lang", str "py") ]) ]);
  lm2 "asst-custom-opts-noextra" ~custom:custom_opts
    (asst "" None [ call "c1" "cf" (obj [ ("code", str "print(1)") ]) ]);
  lm2 "asst-custom-opts-saved"
    ~custom:custom_opts
    (asst "" None
       [
         calln "c1" "cf"
           (obj [ ("code", str "print(1)"); ("lang", str "py") ])
           (Some
              [
                ( "openai",
                  obj [ ("header", str "// @options: {\"lang\":\"py\"}") ] );
              ]);
       ]);
  lm2 "asst-custom-opts-saved-stale"
    ~custom:custom_opts
    (asst "" None
       [
         calln "c1" "cf"
           (obj [ ("code", str "print(1)"); ("lang", str "js") ])
           (Some
              [
                ( "openai",
                  obj [ ("header", str "// @options: {\"lang\":\"py\"}") ] );
              ]);
       ]);
  lm2 "asst-custom-opts-saved-bad"
    ~custom:custom_opts
    (asst "" None
       [
         calln "c1" "cf"
           (obj [ ("code", str "print(1)"); ("lang", str "py") ])
           (Some [ ("openai", obj [ ("header", str "not a header") ]) ]);
       ]);
  lm2 "asst-mixed-calls" ~custom:custom_text
    (asst "t" (Some "r")
       [ call "c1" "cf" (obj [ ("input", str "x") ]); call "c2" "fn" (obj []) ]);

  case "text_content";
  line (j (P.text_content "abc" None));
  line (j (P.text_content "abc" marker));
  line (j (P.text_content "" marker_ttl));

  case "lower_message_cached";
  let lmc label ?(custom = []) ?(groq = false) marker msg =
    line (label ^ " " ^ raised (fun () -> j (P.lower_message_cached ~custom ~groq marker msg)))
  in
  lmc "system-marker" marker (P.System "s");
  lmc "system-nomarker" None (P.System "s");
  lmc "update-marker" marker (P.System_update "u & v");
  lmc "user-marker" marker (P.User "u");
  lmc "asst-empty-calls-marker" marker (asst "" None [ call "c1" "f" (obj []) ]);
  lmc "asst-empty-calls-nomarker" None (asst "" None [ call "c1" "f" (obj []) ]);
  lmc "asst-text-marker" marker (asst "t" (Some "r") []);
  lmc "asst-groq-marker" ~groq:true marker (asst "t" (Some "r") []);
  lmc "user-content-marker" marker
    (P.User_content [ media_part (bytes_asset "x" "image/png") None; txt "t" ]);
  lmc "asst-content-marker" marker (P.Assistant_content [ txt "a" ]);
  lmc "asst-content-media-marker" marker
    (P.Assistant_content [ media_part (bytes_asset "x" "image/png") None ]);
  lmc "compaction-marker" marker
    (P.Assistant_compaction { provider = "p"; id = None; encrypted = None; text = Some "s" });
  lmc "effort-marker" marker (P.Effort_update None);
  lmc "tool-result-marker" marker (P.Tool_result { id = "c"; content = "done" });
  lmc "tool-result-content-marker" marker
    (P.Tool_result_content { id = "c"; content = [ txt "a"; txt "b" ] });
  lmc "tool-result-content-nomarker" None
    (P.Tool_result_content { id = "c"; content = [ txt "a" ] });
  lmc "tool-result-content-media-marker" marker
    (P.Tool_result_content
       { id = "c"; content = [ txt "a"; media_part (bytes_asset "x" "image/png") None ] });
  lmc "asst-custom-marker" ~custom:custom_text marker
    (asst "" None [ call "c1" "cf" (obj [ ("input", str "x") ]) ]);

  case "lower_messages_cached";
  let lmcs label ?(custom = []) ?(groq = false) marker msg =
    line
      (label ^ " "
      ^ raised (fun () ->
            "["
            ^ String.concat ","
                (List.map j (P.lower_messages_cached ~custom ~groq marker msg))
            ^ "]"))
  in
  lmcs "plain" None (P.User "u");
  lmcs "trc-media" None
    (P.Tool_result_content
       {
         id = "c";
         content =
           [
             txt "a";
             media_part (bytes_asset "x" "image/png") None;
             media_part (url_asset "https://x/v.mp4" "video/mp4") None;
           ];
       });
  lmcs "trc-media-marker" marker
    (P.Tool_result_content
       { id = "c"; content = [ txt "a"; media_part (bytes_asset "x" "image/png") None ] });
  lmcs "trc-nomedia" marker (P.Tool_result_content { id = "c"; content = [ txt "a" ] });
  lmcs "trc-media-bad" None
    (P.Tool_result_content
       { id = "c"; content = [ media_part (bytes_asset "x" "text/plain") None ] });

  case "has_tool_history";
  let hth label msgs = line (label ^ " " ^ string_of_bool (P.has_tool_history msgs)) in
  hth "none" [ P.User "u"; asst "t" None [] ];
  hth "calls" [ asst "" None [ call "c" "f" (obj []) ] ];
  hth "tool-result" [ P.Tool_result { id = "c"; content = "" } ];
  hth "tool-result-content" [ P.Tool_result_content { id = "c"; content = [] } ];
  hth "empty" [];
  hth "asst-content" [ P.Assistant_content [ txt "x" ] ];

  case "contains_sub";
  let cs h n = line (Printf.sprintf "%s|%s -> %b" (esc h) (esc n) (P.contains_sub h n)) in
  cs "hello" "ell";
  cs "hello" "";
  cs "" "";
  cs "" "a";
  cs "aaa" "aa";
  cs "abc" "abcd";
  cs "abc" "abc";
  cs "aBc" "b";

  case "contains_ci";
  let ci h n = line (Printf.sprintf "%s|%s -> %b" (esc h) (esc n) (P.contains_ci h n)) in
  ci "Hello" "ELL";
  ci "Hello" "";
  ci "" "a";
  ci "AbC" "aBc";
  ci "xyz" "Q";

  case "provider-detect";
  let detect label provider base_url =
    let r = { (req []) with provider; base_url } in
    line
      (Printf.sprintf "%s max=%s store=%b strict=%b" label (P.max_tokens_field r)
         (P.supports_store r) (P.supports_strict_mode r))
  in
  List.iter
    (fun p -> detect ("p:" ^ p) p "")
    [
      "deepseek"; "moonshotai"; "togetherai"; "zai"; "zai-coding-plan";
      "zhipuai"; "zhipuai-coding-plan"; "nvidia"; "cerebras"; "chutes";
      "cloudflare-ai-gateway"; "cloudflare-workers-ai"; "cohere"; "openai";
      "azure"; "DeepSeek"; "OPENAI"; "moonshotai-cn"; "together"; "alibaba";
      "groq"; "anthropic"; ""; "openai-compatible";
    ];
  List.iter
    (fun u -> detect ("u:" ^ u) "custom" u)
    [
      "https://api.deepseek.com/v1"; "https://api.moonshot.ai/v1";
      "https://api.moonshot.cn/v1"; "https://api.together.xyz/v1";
      "https://api.z.ai/v1"; "https://api.cohere.ai/v1";
      "https://open.bigmodel.cn/api"; "https://integrate.api.nvidia.com/v1";
      "https://api.cerebras.ai/v1"; "https://llm.chutes.ai/v1";
      "https://gateway.ai.cloudflare.com/v1"; "https://api.cloudflare.com/v1";
      "https://api.openai.com/v1"; "https://x.openai.azure.com/";
      "https://x.cognitiveservices.azure.com/"; "https://x.services.ai.azure.com/";
      "https://maas.aliyuncs.com/v1"; "https://dashscope.aliyuncs.com/v1";
      "https://API.OPENAI.COM/v1"; "https://example.com/v1"; "";
      "https://api.together.ai.evil.com/"; "deepseek.com";
    ];
  detect "both" "openai" "https://api.deepseek.com/v1";

  case "explicit_of_request";
  let eo label (r : P.request) = line (label ^ " " ^ render_explicit (P.explicit_of_request r)) in
  eo "some-none" { (req []) with cache_explicit = Some CP.No_explicit };
  eo "some-all" { (req []) with cache_explicit = Some CP.Explicit_all };
  eo "some-targets"
    {
      (req []) with
      cache_explicit =
        Some (CP.Explicit_targets { targets = [ "tools" ]; max_breakpoints = Some 2 });
    };
  eo "digitalocean" (req ~provider:"digitalocean" []);
  eo "do-url" { (req ~provider:"custom" []) with base_url = "https://inference.do-ai.run/v1" };
  eo "openrouter-anthropic" (req ~provider:"openrouter" ~model:"anthropic/claude" []);
  eo "openrouter-tilde" (req ~provider:"openrouter" ~model:"~anthropic/claude" []);
  eo "openrouter-qwen" (req ~provider:"openrouter" ~model:"qwen/qwen3" []);
  eo "openrouter-alibaba-qwen" (req ~provider:"openrouter" ~model:"alibaba/qwen3" []);
  eo "openrouter-other" (req ~provider:"openrouter" ~model:"openai/gpt" []);
  eo "openrouter-url" { (req ~provider:"custom" ~model:"anthropic/x" []) with base_url = "https://openrouter.ai/api" };
  eo "alibaba-qwen" (req ~provider:"alibaba" ~model:"qwen-max" []);
  eo "alibaba-QWEN" (req ~provider:"alibaba" ~model:"QWEN-max" []);
  eo "alibaba-qwe" (req ~provider:"alibaba" ~model:"qwe" []);
  eo "alibaba-other" (req ~provider:"alibaba" ~model:"deepseek-v3" []);
  eo "plain" (req []);
  eo "do-case" (req ~provider:"DigitalOcean" []);

  case "split_system";
  let ss label msgs =
    let system, offset, rest = P.split_system msgs in
    line
      (Printf.sprintf "%s system=[%s] offset=%d rest=%d" label
         (String.concat "," (List.map esc system)) offset (List.length rest))
  in
  ss "none" [ P.User "u" ];
  ss "one" [ P.System "a"; P.User "u" ];
  ss "two" [ P.System "a"; P.System "b"; P.User "u" ];
  ss "all" [ P.System "a"; P.System "b" ];
  ss "empty" [];
  ss "later-system" [ P.User "u"; P.System "a" ];
  ss "update-not-system" [ P.System_update "a"; P.System "b" ];

  case "abstract_message";
  let am label msg =
    let m = P.abstract_message msg in
    line
      (Printf.sprintf "%s role=%s parts=[%s] marker=%b" label m.role
         (String.concat ","
            (List.map
               (fun (p : CP.part) ->
                 p.kind ^ (match p.cache with None -> "" | Some h -> "(" ^ render_hint h ^ ")"))
               m.content))
         m.marker)
  in
  am "system" (P.System "s");
  am "update" (P.System_update "s");
  am "user" (P.User "u");
  am "user-content"
    (P.User_content [ txt "a"; media_part (bytes_asset "x" "image/png") None; txt "b" ]);
  am "user-content-empty" (P.User_content []);
  am "asst-full" (asst "t" (Some "r") [ call "c1" "f" (obj []); call "c2" "g" (obj []) ]);
  am "asst-text-only" (asst "t" None []);
  am "asst-reasoning-only" (asst "" (Some "r") []);
  am "asst-empty" (asst "" None []);
  am "asst-calls-only" (asst "" None [ call "c" "f" (obj []) ]);
  am "asst-content"
    (P.Assistant_content [ txt "a"; media_part (bytes_asset "x" "image/png") None ]);
  am "compaction"
    (P.Assistant_compaction { provider = "p"; id = None; encrypted = None; text = None });
  am "effort" (P.Effort_update None);
  am "tool-result" (P.Tool_result { id = "c"; content = "x" });
  am "tool-result-content" (P.Tool_result_content { id = "c"; content = [ txt "x" ] });

  case "cache_placement";
  let cp label (r : P.request) = line (label ^ " " ^ render_manual (P.cache_placement r)) in
  let msgs_basic =
    [ P.System "sys"; P.User "u1"; asst "a1" None []; P.User "u2" ]
  in
  cp "no-explicit" (req msgs_basic);
  cp "explicit-all-auto" { (req msgs_basic) with cache_explicit = Some CP.Explicit_all };
  cp "explicit-all-none-policy"
    { (req msgs_basic) with cache_explicit = Some CP.Explicit_all; cache = Some CP.None_policy };
  cp "explicit-all-object-ttl"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object { tools = None; system = None; messages = None; ttl = Some "1h" });
    };
  cp "explicit-all-tools"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool "f" (obj []); tool "g" (obj []) ];
    };
  cp "object-tools-off"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool "f" (obj []) ];
      cache =
        Some
          (CP.Object
             { tools = Some false; system = Some false; messages = Some None; ttl = None });
    };
  cp "object-latest-user"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some CP.Latest_user_message); ttl = None;
             });
    };
  cp "object-latest-assistant"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some CP.Latest_assistant); ttl = None;
             });
    };
  cp "object-tail2"
    {
      (req [ P.User "u1"; asst "a1" None []; P.User "u2"; asst "a2" None []; P.User "u3" ]) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some (CP.Tail 2)); ttl = None;
             });
    };
  cp "object-tail0"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some (CP.Tail 0)); ttl = None;
             });
    };
  cp "object-tail9"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some (CP.Tail 9)); ttl = None;
             });
    };
  cp "two-systems"
    {
      (req [ P.System "s1"; P.System "s2"; P.User "u" ]) with
      cache_explicit = Some CP.Explicit_all;
    };
  cp "three-systems"
    {
      (req [ P.System "s1"; P.System "s2"; P.System "s3"; P.User "u" ]) with
      cache_explicit = Some CP.Explicit_all;
    };
  cp "qwen-targets"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.qwen;
      tools = [ tool "f" (obj []) ];
    };
  cp "targets-tools-only"
    {
      (req msgs_basic) with
      cache_explicit =
        Some (CP.Explicit_targets { targets = [ "tools" ]; max_breakpoints = None });
      tools = [ tool "f" (obj []) ];
    };
  cp "cap1"
    {
      (req msgs_basic) with
      cache_explicit =
        Some
          (CP.Explicit_targets
             { targets = [ "tools"; "system"; "messages" ]; max_breakpoints = Some 1 });
      tools = [ tool "f" (obj []) ];
    };
  cp "cap0"
    {
      (req msgs_basic) with
      cache_explicit =
        Some
          (CP.Explicit_targets
             { targets = [ "tools"; "system"; "messages" ]; max_breakpoints = Some 0 });
      tools = [ tool "f" (obj []) ];
    };
  cp "cap-negative"
    {
      (req msgs_basic) with
      cache_explicit =
        Some
          (CP.Explicit_targets
             { targets = [ "tools"; "system"; "messages" ]; max_breakpoints = Some (-2) });
      tools = [ tool "f" (obj []) ];
    };
  cp "manual-hints"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool "f" (obj []); tool "g" (obj []) ];
      cache_manual =
        manual ~tools:[ (0, hint (Some "5m")) ] ~system:[ (0, hint None) ]
          ~messages:[ ((3, 0), hint (Some "1h")) ] ();
    };
  cp "manual-in-system-region"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 0), hint None) ] ();
    };
  cp "manual-consumes-budget"
    {
      (req
         [
           P.System "s"; P.User "u1"; P.User "u2"; P.User "u3"; P.User "u4";
           P.User "u5";
         ]) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool "f" (obj []) ];
      cache_manual =
        manual
          ~messages:
            [
              ((1, 0), hint None); ((2, 0), hint None); ((3, 0), hint None);
              ((4, 0), hint None);
            ]
          ();
    };
  cp "manual-no-explicit"
    {
      (req msgs_basic) with
      cache_manual = manual ~messages:[ ((1, 0), hint (Some "5m")) ] ();
    };
  cp "mark-media-message"
    {
      (req
         [
           P.User_content [ media_part (bytes_asset "x" "image/png") None ];
           P.User "u";
         ]) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some (CP.Tail 2)); ttl = None;
             });
    };
  cp "mark-reasoning-only"
    {
      (req [ asst "" (Some "r") []; P.User "u" ]) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some (CP.Tail 2)); ttl = None;
             });
    };
  cp "mark-toolcall-only"
    {
      (req [ asst "" None [ call "c" "f" (obj []) ]; P.User "u" ]) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some (CP.Tail 2)); ttl = None;
             });
    };
  cp "mark-compaction"
    {
      (req
         [
           P.Assistant_compaction
             { provider = "p"; id = None; encrypted = None; text = None };
           P.User "u";
         ]) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some (CP.Tail 2)); ttl = None;
             });
    };
  cp "mark-last-text"
    {
      (req
         [
           P.User_content
             [ txt "a"; media_part (bytes_asset "x" "image/png") None; txt "b" ];
         ]) with
      cache_explicit = Some CP.Explicit_all;
    };
  cp "latest-user-none"
    {
      (req [ asst "a" None [] ]) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object
             {
               tools = None; system = None;
               messages = Some (Some CP.Latest_user_message); ttl = None;
             });
    };
  cp "empty-messages" { (req []) with cache_explicit = Some CP.Explicit_all };
  cp "manual-out-of-range"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual =
        manual ~tools:[ (5, hint None) ] ~system:[ (3, hint None) ]
          ~messages:[ ((9, 0), hint None); ((1, 7), hint None) ] ();
    };
  cp "manual-dup-hints"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual =
        manual ~messages:[ ((1, 0), hint (Some "a")); ((1, 0), hint (Some "b")) ] ();
    };

  case "cache_markers";
  let cm label (r : P.request) =
    let mm, tm = P.cache_markers r in
    line
      (Printf.sprintf "%s messages=[%s] tools=[%s]" label
         (String.concat ","
            (List.map
               (fun (i, m) ->
                 string_of_int i ^ "="
                 ^ (match m with None -> "-" | Some v -> j v))
               mm))
         (String.concat ","
            (List.map (function None -> "-" | Some v -> j v) tm)))
  in
  cm "writer-off" (req msgs_basic);
  cm "writer-off-tools" { (req msgs_basic) with tools = [ tool "f" (obj []) ] };
  cm "writer-forced-on-manual"
    {
      (req msgs_basic) with
      cache_marker_writer = Some true;
      cache_manual = manual ~messages:[ ((1, 0), hint (Some "5m")) ] ();
    };
  cm "writer-forced-off"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache_marker_writer = Some false;
    };
  cm "explicit-all"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool "f" (obj []) ];
    };
  cm "explicit-all-ttl"
    {
      (req msgs_basic) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object { tools = None; system = None; messages = None; ttl = Some "1h" });
      tools = [ tool "f" (obj []) ];
    };
  cm "budget-exhausted"
    {
      (req
         [
           P.System "s"; P.User "u1"; P.User "u2"; P.User "u3"; P.User "u4";
           P.User "u5";
         ]) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool "f" (obj []); tool "g" (obj []) ];
      cache_manual =
        manual
          ~messages:
            [
              ((1, 0), hint None); ((2, 0), hint None); ((3, 0), hint None);
              ((4, 0), hint None); ((5, 0), hint None);
            ]
          ();
    };
  cm "asst-reasoning-part"
    {
      (req [ asst "t" (Some "r") [] ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 1), hint None) ] ();
    };
  cm "asst-reasoning-part0"
    {
      (req [ asst "t" (Some "r") [] ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 0), hint None) ] ();
    };
  cm "asst-empty-text-hint"
    {
      (req [ asst "" (Some "r") [] ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 0), hint None) ] ();
    };
  cm "user-content-first-text"
    {
      (req
         [
           P.User_content
             [ media_part (bytes_asset "x" "image/png") None; txt "a"; txt "b" ];
         ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 2), hint None) ] ();
    };
  cm "user-content-hint-on-media"
    {
      (req
         [
           P.User_content
             [ media_part (bytes_asset "x" "image/png") None; txt "a" ];
         ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 0), hint None) ] ();
    };
  cm "compaction-effort"
    {
      (req
         [
           P.Assistant_compaction
             { provider = "p"; id = None; encrypted = None; text = None };
           P.Effort_update None;
         ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual =
        manual ~messages:[ ((0, 0), hint None); ((1, 0), hint None) ] ();
    };
  cm "tool-result-hint"
    {
      (req [ P.Tool_result { id = "c"; content = "x" } ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 0), hint (Some "5m")) ] ();
    };
  cm "system-hints"
    {
      (req [ P.System "s1"; P.System "s2"; P.User "u" ]) with
      cache_explicit = Some CP.Explicit_all;
    };
  cm "openrouter-derived"
    (req ~provider:"openrouter" ~model:"anthropic/claude" msgs_basic);

  case "body";
  let bd label (r : P.request) =
    line (label ^ " " ^ raised (fun () -> j (P.body r)))
  in
  bd "minimal" (req [ P.User "hi" ]);
  bd "system-user" (req [ P.System "sys"; P.User "hi" ]);
  bd "empty-messages" (req []);
  bd "no-stream-usage" { (req [ P.User "hi" ]) with stream_usage = false };
  bd "update-first" (req [ P.System_update "u1"; P.User "hi" ]);
  bd "update-after-user" (req [ P.User "hi"; P.System_update "note" ]);
  bd "update-after-asst" (req [ asst "a" None []; P.System_update "note" ]);
  bd "update-after-system" (req [ P.System "s"; P.System_update "note" ]);
  bd "update-twice" (req [ P.User "hi"; P.System_update "n1"; P.System_update "n2" ]);
  bd "update-after-user-content-media"
    (req
       [
         P.User_content [ txt "t"; media_part (bytes_asset "x" "image/png") None ];
         P.System_update "note";
       ]);
  bd "update-after-user-content-text"
    (req [ P.User_content [ txt "a"; txt "b" ]; P.System_update "note" ]);
  bd "update-after-tool-hoist"
    (req
       [
         P.Tool_result_content
           { id = "c"; content = [ txt "r"; media_part (bytes_asset "x" "image/png") None ] };
         P.System_update "note";
       ]);
  bd "update-marker-merge"
    {
      (req [ P.User "hi"; P.System_update "note" ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((1, 0), hint None) ] ();
    };
  bd "update-marker-array-prev"
    {
      (req
         [
           P.User_content [ txt "t"; media_part (bytes_asset "x" "image/png") None ];
           P.System_update "note";
         ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((1, 0), hint None) ] ();
    };
  bd "update-prev-marker"
    {
      (req [ P.User "hi"; P.System_update "note" ]) with
      cache_explicit = Some CP.Explicit_all;
      cache_manual = manual ~messages:[ ((0, 0), hint None) ] ();
    };
  bd "tools-function"
    (with_tools [ tool "f" schema_text; tool "g" (obj []) ] (req [ P.User "hi" ]));
  bd "tools-strict-off-provider"
    (with_tools [ tool "f" schema_text ] (req ~provider:"moonshotai" [ P.User "hi" ]));
  bd "tools-strict-off-url"
    {
      (with_tools [ tool "f" schema_text ] (req ~provider:"custom" [ P.User "hi" ])) with
      base_url = "https://api.together.xyz/v1";
    };
  bd "tools-empty-history"
    (req [ asst "" None [ call "c1" "f" (obj []) ]; P.Tool_result { id = "c1"; content = "ok" } ]);
  bd "tools-empty-nohistory" (req [ P.User "hi" ]);
  bd "tools-custom-text"
    {
      (with_tools [ tool_ff "cf" schema_text (Ai_freeform.Text None) ] (req [ P.User "hi" ])) with
      freeform_formats = [ "text" ];
    };
  bd "tools-custom-lark"
    {
      (with_tools
         [ tool_ff "cf" schema_code (Ai_freeform.Lark { grammar = "start: /x/"; field = None }) ]
         (req [ P.User "hi" ])) with
      freeform_formats = [ "lark" ];
    };
  bd "tools-custom-regex"
    {
      (with_tools
         [ tool_ff "cf" schema_code (Ai_freeform.Regex { pattern = "[a-z]+"; field = Some "code" }) ]
         (req [ P.User "hi" ])) with
      freeform_formats = [ "regex" ];
    };
  bd "tools-custom-opts"
    {
      (with_tools [ tool_ff "cf" schema_two (Ai_freeform.Text (Some "code")) ] (req [ P.User "hi" ])) with
      freeform_formats = [ "text"; "lark" ];
    };
  bd "tools-custom-opts-textonly"
    {
      (with_tools [ tool_ff "cf" schema_two (Ai_freeform.Text (Some "code")) ] (req [ P.User "hi" ])) with
      freeform_formats = [ "text" ];
    };
  bd "tools-custom-notaccepted"
    {
      (with_tools [ tool_ff "cf" schema_text (Ai_freeform.Text None) ] (req [ P.User "hi" ])) with
      freeform_formats = [ "lark" ];
    };
  bd "tool-choice-auto"
    { (with_tools [ tool "f" schema_text ] (req [ P.User "hi" ])) with tool_choice = Some P.Auto };
  bd "tool-choice-none"
    { (with_tools [ tool "f" schema_text ] (req [ P.User "hi" ])) with tool_choice = Some P.None_choice };
  bd "tool-choice-required"
    { (with_tools [ tool "f" schema_text ] (req [ P.User "hi" ])) with tool_choice = Some P.Required };
  bd "tool-choice-fn"
    { (with_tools [ tool "f" schema_text ] (req [ P.User "hi" ])) with tool_choice = Some (P.Function "f") };
  bd "tool-choice-fn-custom"
    {
      (with_tools [ tool_ff "cf" schema_text (Ai_freeform.Text None) ] (req [ P.User "hi" ])) with
      freeform_formats = [ "text" ];
      tool_choice = Some (P.Function "cf");
    };
  bd "tool-choice-fn-missing"
    { (with_tools [ tool "f" schema_text ] (req [ P.User "hi" ])) with tool_choice = Some (P.Function "nope") };
  bd "tool-choice-fn-missing-notools"
    { (req [ P.User "hi" ]) with tool_choice = Some (P.Function "nope") };
  bd "tool-choice-fn-missing-quote"
    { (req [ P.User "hi" ]) with tool_choice = Some (P.Function "a\"b\\c\nd\x01\xc3\xa9\x7f") };
  bd "tool-choice-auto-notools" { (req [ P.User "hi" ]) with tool_choice = Some P.Auto };
  bd "options-basic"
    {
      (req [ P.User "hi" ]) with
      max_tokens = Some 100;
      temperature = Some 0.7;
      top_p = Some 1.0;
      frequency_penalty = Some (-0.5);
      presence_penalty = Some 0.0;
      seed = Some 42;
      stop = Some [ "END"; "\n\n" ];
      reasoning_effort = Some "high";
    };
  bd "options-floats"
    {
      (req [ P.User "hi" ]) with
      temperature = Some 2.0;
      top_p = Some 0.001;
      frequency_penalty = Some 1e20;
      presence_penalty = Some (1.0 /. 3.0);
    };
  bd "options-stop-empty" { (req [ P.User "hi" ]) with stop = Some [] };
  bd "options-seed-neg" { (req [ P.User "hi" ]) with seed = Some (-7); max_tokens = Some 0 };
  bd "max-tokens-deepseek" { (req ~provider:"deepseek" [ P.User "hi" ]) with max_tokens = Some 5 };
  bd "store-openai" (req [ P.User "hi" ]);
  bd "store-openai-true" { (req [ P.User "hi" ]) with store = Some true };
  bd "store-azure" (req ~provider:"azure" [ P.User "hi" ]);
  bd "store-deepseek" { (req ~provider:"deepseek" [ P.User "hi" ]) with store = Some true };
  bd "store-url" { (req ~provider:"custom" [ P.User "hi" ]) with base_url = "https://api.openai.com/v1" };
  bd "misc-fields"
    {
      (with_tools [ tool "f" schema_text ] (req [ P.User "hi" ])) with
      prompt_cache_key = Some "key1";
      verbosity = Some "low";
      service_tier = Some "flex";
      parallel_tool_calls = Some false;
      metadata = Some [ ("a", "1"); ("b", "2"); ("a", "3") ];
      safety_identifier = Some "user-9";
    };
  bd "parallel-notools" { (req [ P.User "hi" ]) with parallel_tool_calls = Some true };
  bd "ttl-24h"
    {
      (req [ P.User "hi" ]) with
      cache =
        Some
          (CP.Object { tools = None; system = None; messages = None; ttl = Some "24h" });
    };
  bd "ttl-5m"
    {
      (req [ P.User "hi" ]) with
      cache =
        Some
          (CP.Object { tools = None; system = None; messages = None; ttl = Some "5m" });
    };
  bd "ttl-explicit-all"
    {
      (req [ P.User "hi" ]) with
      cache_explicit = Some CP.Explicit_all;
      cache =
        Some
          (CP.Object { tools = None; system = None; messages = None; ttl = Some "24h" });
    };
  bd "ttl-none-policy" { (req [ P.User "hi" ]) with cache = Some CP.None_policy };
  bd "ttl-auto" { (req [ P.User "hi" ]) with cache = Some CP.Auto };
  bd "groq-default" { (req ~provider:"groq" ~model:"llama-3" [ P.User "hi" ]) with groq = true };
  bd "groq-gpt-oss" { (req ~provider:"groq" ~model:"openai/gpt-oss-120b" [ P.User "hi" ]) with groq = true };
  bd "groq-include-reasoning"
    { (req ~provider:"groq" ~model:"llama-3" [ P.User "hi" ]) with groq = true; include_reasoning = Some false };
  bd "groq-format-explicit"
    {
      (req ~provider:"groq" ~model:"llama-3" [ P.User "hi" ]) with
      groq = true;
      reasoning_format = Some "raw";
      include_reasoning = Some true;
      user = Some "u1";
    };
  bd "groq-tools-nostrict"
    {
      (with_tools [ tool "f" schema_text ] (req ~provider:"groq" [ P.User "hi" ])) with
      groq = true;
    };
  bd "groq-fields-ignored-nongroq"
    {
      (req [ P.User "hi" ]) with
      reasoning_format = Some "raw";
      include_reasoning = Some true;
      user = Some "u1";
    };
  bd "groq-reasoning-replay"
    { (req ~provider:"groq" [ asst "t" (Some "think") [] ]) with groq = true };
  bd "cache-markers-in-body"
    {
      (req [ P.System "s"; P.User "u1"; asst "a" None []; P.User "u2" ]) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool "f" schema_text ];
    };
  bd "cache-markers-custom-tool"
    {
      (req [ P.User "u" ]) with
      cache_explicit = Some CP.Explicit_all;
      tools = [ tool_ff "cf" schema_text (Ai_freeform.Text None) ];
      freeform_formats = [ "text" ];
    };
  bd "full-conversation"
    (req
       [
         P.System "sys";
         P.User "q1";
         asst "a1" (Some "thinking") [ call "c1" "f" (obj [ ("x", int 1) ]) ];
         P.Tool_result { id = "c1"; content = "result" };
         P.User_content [ txt "q2 "; media_part (bytes_asset "img" "image/png") None ];
         P.System_update "note";
       ]);
  bd "raised-asst-media"
    (req [ P.Assistant_content [ media_part (bytes_asset "x" "image/png") None ] ]);
  bd "raised-effort" (req [ P.Effort_update (Some "low") ]);
  bd "raised-media-unsupported"
    (req [ P.User_content [ media_part (bytes_asset "x" "text/plain") None ] ]);
  bd "raised-order"
    {
      (req [ P.Effort_update None ]) with
      tool_choice = Some (P.Function "nope");
    };
  bd "raised-compaction"
    (req
       [
         P.Assistant_compaction
           { provider = "openai"; id = Some "i"; encrypted = Some "e"; text = None };
       ]);
  bd "custom-call-replay"
    {
      (req
         [
           asst "" None
             [ call "c1" "cf" (obj [ ("code", str "x=1"); ("lang", str "py") ]) ];
         ]) with
      tools = [ tool_ff "cf" schema_two (Ai_freeform.Text (Some "code")) ];
      freeform_formats = [ "text"; "lark" ];
    };

  case "framing_error";
  line (render_error (P.framing_error "boom"));
  line (render_error (P.framing_error ""));

  case "classify";
  let cl label ?status ?code ?raw_body ?url ?headers ?retry_after_ms ?cause message =
    line
      (label ^ " "
      ^ render_error
          (P.classify ~message ?status ?code ?raw_body ?url ?headers
             ?retry_after_ms ?cause ()))
  in
  cl "plain" "something broke";
  cl "status500" ~status:500 "internal error";
  cl "status401" ~status:401 "unauthorized";
  cl "status403" ~status:403 "forbidden";
  cl "status429" ~status:429 "rate limit exceeded";
  cl "status429-retry" ~status:429 ~retry_after_ms:1500 "slow down";
  cl "status413" ~status:413 "payload too large";
  cl "status400" ~status:400 "bad request";
  cl "status404" ~status:404 "model not found";
  cl "context-overflow" ~status:400 "This model's maximum context length is 8192 tokens";
  cl "quota" ~status:429 "You exceeded your current quota";
  cl "code-caller" ~code:"my_code" "plain failure";
  cl "code-body-json" ~status:400 ~raw_body:"{\"error\":{\"code\":\"context_length_exceeded\",\"message\":\"too long\"}}" "too long";
  cl "code-body-rate" ~status:429 ~raw_body:"{\"error\":{\"code\":\"rate_limit_exceeded\"}}" "limited";
  cl "code-body-beats-caller" ~status:400 ~code:"caller_code" ~raw_body:"{\"error\":{\"code\":\"invalid_api_key\"}}" "auth failed";
  cl "headers" ~status:503 ~url:"https://api.example.com/v1" ~headers:[ ("X-Should-Retry", "false"); ("Content-Type", "application/json") ] "service unavailable";
  cl "headers-no-status" ~headers:[ ("x-a", "1") ] "no status";
  cl "status-no-headers" ~status:500 ~url:"https://x" "err";
  cl "amzn" ~status:400 ~headers:[ ("x-amzn-errortype", "ThrottlingException") ] "throttled";
  cl "cause" ~cause:"decode failed at 3" "bad frame";
  cl "empty-message" "";
  cl "network" "connection reset by peer";
  cl "timeout" "request timed out after 30s";
  cl "content-filter" ~status:400 "content_filter triggered";
  cl "body-notjson" ~status:500 ~raw_body:"<html>oops</html>" "server error";
  cl "retry-only-quota" ~status:500 ~retry_after_ms:99 "internal";
  cl "status200" ~status:200 "weird ok";
  cl "status302" ~status:302 "redirect";
  cl "billing" ~status:402 "insufficient balance";
  cl "overloaded" ~status:529 "overloaded";

  case "with_http";
  let wh label (e : P.error) =
    line
      (label ^ " "
      ^ render_error
          (P.with_http e ~url:"https://api.example.com/v1/chat" ~status:429
             ~headers:[ ("Retry-After", "3"); ("X-Custom", "v") ]))
  in
  wh "framing" (P.framing_error "bad");
  wh "status-kept" (P.classify ~message:"m" ~status:401 ());
  wh "status-filled" (P.classify ~message:"m" ());
  wh "http-replaced"
    (P.classify ~message:"m" ~status:500 ~headers:[ ("a", "b") ] ~url:"https://old" ());

  case "map_finish_reason";
  List.iter
    (fun s ->
      line
        (esc s ^ " -> "
        ^ (match P.map_finish_reason s with
           | Ok r -> "ok " ^ Turn.finish_reason_to_string r
           | Error e -> "err " ^ render_error e)))
    [
      "stop"; "end"; "length"; "model_context_window_exceeded";
      "content_filter"; "sensitive"; "function_call"; "tool_calls"; "error";
      "network_error"; ""; "STOP"; "stop_reason"; "max_tokens"; "abort";
    ];

  case "sum_tokens";
  let st label values = line (label ^ " " ^ opt_f (P.sum_tokens values)) in
  st "empty" [];
  st "none" [ None ];
  st "one" [ Some 1.5 ];
  st "mixed" [ Some 1.0; None; Some 2.25 ];
  st "exact" [ Some 0.1; Some 0.2; Some 0.3 ];
  st "inf" [ Some 1.0; Some infinity ];
  st "nan" [ Some nan ];
  st "negzero" [ Some (-0.0) ];
  st "big" [ Some 1e308; Some 1e308 ];

  case "map_usage";
  let mu label usage =
    line
      (label ^ " "
      ^ (match P.map_usage usage with None -> "-" | Some u -> render_usage u))
  in
  mu "none" None;
  mu "null" (Some M.Null);
  mu "array" (Some (arr []));
  mu "string" (Some (str "x"));
  mu "int" (Some (int 5));
  mu "empty-obj" (Some (obj []));
  mu "basic"
    (Some (obj [ ("prompt_tokens", int 100); ("completion_tokens", int 20); ("total_tokens", int 120) ]));
  mu "floats"
    (Some (obj [ ("prompt_tokens", flt 100.5); ("completion_tokens", flt 20.25) ]));
  mu "cached-details"
    (Some
       (obj
          [
            ("prompt_tokens", int 100);
            ("completion_tokens", int 10);
            ( "prompt_tokens_details",
              obj [ ("cached_tokens", int 40); ("cache_write_tokens", int 5) ] );
            ("completion_tokens_details", obj [ ("reasoning_tokens", int 3) ]);
          ]));
  mu "cached-hit-fallback"
    (Some
       (obj
          [
            ("prompt_tokens", int 100);
            ("prompt_cache_hit_tokens", int 30);
            ("prompt_tokens_details", obj [ ("audio_tokens", int 1) ]);
          ]));
  mu "cached-top"
    (Some (obj [ ("prompt_tokens", int 100); ("cached_tokens", int 25) ]));
  mu "cached-read-input"
    (Some (obj [ ("prompt_tokens", int 100); ("cache_read_input_tokens", int 25) ]));
  mu "cache-write-created"
    (Some
       (obj
          [
            ("prompt_tokens", int 100);
            ("cache_created_input_tokens", int 7);
            ("prompt_tokens_details", obj []);
          ]));
  mu "reasoning-top"
    (Some (obj [ ("completion_tokens", int 10); ("reasoning_tokens", int 4) ]));
  mu "reasoning-details-nofield"
    (Some
       (obj
          [
            ("completion_tokens", int 10);
            ("reasoning_tokens", int 4);
            ("completion_tokens_details", obj [ ("audio_tokens", int 1) ]);
          ]));
  mu "total-with-reasoning"
    (Some
       (obj
          [
            ("prompt_tokens", int 100); ("completion_tokens", int 10);
            ("reasoning_tokens", int 5); ("total_tokens", int 115);
          ]));
  mu "total-mismatch"
    (Some
       (obj
          [
            ("prompt_tokens", int 100); ("completion_tokens", int 10);
            ("reasoning_tokens", int 5); ("total_tokens", int 110);
          ]));
  mu "total-float-rounding"
    (Some
       (obj
          [
            ("prompt_tokens", flt 0.1); ("completion_tokens", flt 0.2);
            ("reasoning_tokens", flt 0.3); ("total_tokens", flt 0.6);
          ]));
  mu "total-float-exact"
    (Some
       (obj
          [
            ("prompt_tokens", flt 0.1); ("completion_tokens", flt 0.2);
            ("reasoning_tokens", flt 0.3);
            ("total_tokens", flt (0.1 +. 0.2 +. 0.3));
          ]));
  mu "noncached-clamp"
    (Some
       (obj
          [
            ("prompt_tokens", int 10);
            ("prompt_tokens_details",
             obj [ ("cached_tokens", int 8); ("cache_write_tokens", int 5) ]);
          ]));
  mu "noncached-exact"
    (Some
       (obj
          [
            ("prompt_tokens", int 10);
            ("prompt_tokens_details", obj [ ("cached_tokens", int 10) ]);
          ]));
  mu "no-input" (Some (obj [ ("completion_tokens", int 5) ]));
  mu "cost"
    (Some (obj [ ("prompt_tokens", int 1); ("cost", flt 0.0123) ]));
  mu "cost-int" (Some (obj [ ("cost", int 2) ]));
  mu "cost-negative" (Some (obj [ ("cost", flt (-1.5)) ]));
  mu "cost-zero" (Some (obj [ ("cost", flt 0.0) ]));
  mu "cost-nan" (Some (obj [ ("cost", flt nan) ]));
  mu "cost-inf" (Some (obj [ ("cost", flt infinity) ]));
  mu "copilot"
    (Some (obj [ ("copilot_usage", obj [ ("total_nano_aiu", int 123456789) ]) ]));
  mu "copilot-float"
    (Some (obj [ ("copilot_usage", obj [ ("total_nano_aiu", flt 1.5e11) ]) ]));
  mu "copilot-negative"
    (Some (obj [ ("copilot_usage", obj [ ("total_nano_aiu", int (-5)) ]) ]));
  mu "cost-beats-copilot"
    (Some
       (obj
          [
            ("cost", flt 0.5);
            ("copilot_usage", obj [ ("total_nano_aiu", int 100) ]);
          ]));
  mu "cost-bad-copilot-good"
    (Some
       (obj
          [
            ("cost", flt (-1.0));
            ("copilot_usage", obj [ ("total_nano_aiu", int 100000000000) ]);
          ]));
  mu "total-derived"
    (Some (obj [ ("prompt_tokens", int 3); ("completion_tokens", int 4) ]));
  mu "total-derived-reasoning"
    (Some
       (obj
          [
            ("prompt_tokens", int 3); ("completion_tokens", int 4);
            ("reasoning_tokens", int 2);
          ]));
  mu "huge" (Some (obj [ ("prompt_tokens", flt 1e30); ("completion_tokens", flt 1e30) ]));
  mu "details-nonobj"
    (Some
       (obj
          [
            ("prompt_tokens", int 10);
            ("prompt_tokens_details", str "x");
            ("cached_tokens", int 2);
          ]));

  case "reasoning_delta";
  let rd label delta =
    line
      (label ^ " "
      ^ (match P.reasoning_delta delta with
         | None -> "-"
         | Some (name, text) -> name ^ ":" ^ esc text))
  in
  rd "content" (obj [ ("reasoning_content", str "a") ]);
  rd "reasoning" (obj [ ("reasoning", str "b") ]);
  rd "text" (obj [ ("reasoning_text", str "c") ]);
  rd "priority" (obj [ ("reasoning", str "b"); ("reasoning_content", str "a") ]);
  rd "empty-content" (obj [ ("reasoning_content", str ""); ("reasoning", str "b") ]);
  rd "all-empty" (obj [ ("reasoning_content", str ""); ("reasoning", str ""); ("reasoning_text", str "") ]);
  rd "nonstring" (obj [ ("reasoning_content", int 3); ("reasoning", str "b") ]);
  rd "none" (obj []);
  rd "nonobj" (str "x");

  case "reasoning_detail_text";
  let rdt label hide delta =
    line (label ^ " " ^ opt_s (P.reasoning_detail_text delta ~hide_summary:hide))
  in
  let details items = obj [ ("reasoning_details", arr items) ] in
  rdt "text" false (details [ obj [ ("type", str "reasoning.text"); ("text", str "t1") ] ]);
  rdt "summary-long" false
    (details [ obj [ ("type", str "reasoning.summary"); ("summary", str "s1") ] ]);
  rdt "summary-bare-show" false (details [ obj [ ("type", str "summary"); ("summary", str "s1") ] ]);
  rdt "summary-bare-hide" true (details [ obj [ ("type", str "summary"); ("summary", str "s1") ] ]);
  rdt "summary-long-hide" true
    (details [ obj [ ("type", str "reasoning.summary"); ("summary", str "s1") ] ]);
  rdt "multi" false
    (details
       [
         obj [ ("type", str "reasoning.text"); ("text", str "a") ];
         obj [ ("type", str "reasoning.summary"); ("summary", str "b") ];
         obj [ ("type", str "reasoning.text"); ("text", str "c") ];
       ]);
  rdt "empty-texts" false
    (details
       [
         obj [ ("type", str "reasoning.text"); ("text", str "") ];
         obj [ ("type", str "reasoning.text") ];
       ]);
  rdt "unknown-type" false (details [ obj [ ("type", str "other"); ("text", str "x") ] ]);
  rdt "no-type" false (details [ obj [ ("text", str "x") ] ]);
  rdt "nonarray" false (obj [ ("reasoning_details", obj []) ]);
  rdt "missing" false (obj []);
  rdt "nonobj-item" false (details [ str "x"; obj [ ("type", str "reasoning.text"); ("text", str "t") ] ]);

  case "parser-steps";
  let run_steps label parser payloads =
    line ("SEQ " ^ label);
    List.iteri
      (fun i payload ->
        line (Printf.sprintf " step%d %s" i (render_result (P.step parser payload))))
      payloads
  in
  let tc ?index ?id ?name ?args ?custom_name ?custom_input () =
    let fields = [] in
    let fields = P.opt_field "index" (Option.map int index) fields in
    let fields = P.opt_field "id" (Option.map str id) fields in
    let fields =
      P.opt_field "function"
        (match (name, args) with
         | None, None -> None
         | _ ->
             Some
               (obj
                  (P.opt_field "name" (Option.map str name)
                     (P.opt_field "arguments" (Option.map str args) []))))
        fields
    in
    let fields =
      P.opt_field "custom"
        (match (custom_name, custom_input) with
         | None, None -> None
         | _ ->
             Some
               (obj
                  (P.opt_field "name" (Option.map str custom_name)
                     (P.opt_field "input" (Option.map str custom_input) []))))
        fields
    in
    obj fields
  in
  let pl ?content ?reasoning_content ?reasoning ?reasoning_text ?refusal
      ?details ?tool_calls ?finish ?native_finish ?usage ?choice_usage
      ?(delta = true) () =
    let dfields = [] in
    let dfields = P.opt_field "content" (Option.map str content) dfields in
    let dfields =
      P.opt_field "reasoning_content" (Option.map str reasoning_content) dfields
    in
    let dfields = P.opt_field "reasoning" (Option.map str reasoning) dfields in
    let dfields =
      P.opt_field "reasoning_text" (Option.map str reasoning_text) dfields
    in
    let dfields = P.opt_field "refusal" (Option.map str refusal) dfields in
    let dfields = P.opt_field "reasoning_details" details dfields in
    let dfields =
      P.opt_field "tool_calls" (Option.map arr tool_calls) dfields
    in
    let cfields = [] in
    let cfields = if delta then P.opt_field "delta" (Some (obj dfields)) cfields else cfields in
    let cfields = P.opt_field "finish_reason" (Option.map str finish) cfields in
    let cfields =
      P.opt_field "native_finish_reason" (Option.map str native_finish) cfields
    in
    let cfields = P.opt_field "usage" choice_usage cfields in
    let fields = [ ("choices", arr [ obj cfields ]) ] in
    let fields = P.opt_field "usage" usage fields in
    j (obj fields)
  in
  let usage1 =
    obj [ ("prompt_tokens", int 10); ("completion_tokens", int 5); ("total_tokens", int 15) ]
  in
  run_steps "text-basic" (P.create_parser ())
    [ pl ~content:"Hel" (); pl ~content:"lo" (); pl ~finish:"stop" (); "[DONE]" ];
  run_steps "text-no-done-finish" (P.create_parser ())
    [ pl ~content:"x" (); pl ~finish:"stop" () ];
  run_steps "done-only" (P.create_parser ()) [ "[DONE]" ];
  run_steps "done-twice" (P.create_parser ())
    [ pl ~content:"x" (); pl ~finish:"stop" (); "[DONE]"; "[DONE]" ];
  run_steps "missing-finish" (P.create_parser ()) [ pl ~content:"x" (); "[DONE]" ];
  run_steps "missing-finish-norequire"
    (P.create_parser ~require_finish_reason:false ())
    [ pl ~content:"x" (); "[DONE]" ];
  run_steps "missing-finish-tools-norequire"
    (P.create_parser ~require_finish_reason:false ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      "[DONE]";
    ];
  run_steps "reasoning-content" (P.create_parser ())
    [
      pl ~reasoning_content:"think" ();
      pl ~reasoning_content:"ing" ();
      pl ~content:"ans" ();
      pl ~finish:"stop" ();
      "[DONE]";
    ];
  run_steps "reasoning-fields" (P.create_parser ())
    [
      pl ~reasoning:"r1" ();
      pl ~reasoning_text:"r2" ();
      pl ~reasoning_content:"r3" ();
      pl ~finish:"stop" ();
      "[DONE]";
    ];
  run_steps "reasoning-details" (P.create_parser ())
    [
      pl
        ~details:
          (arr
             [
               obj [ ("type", str "reasoning.text"); ("text", str "d1") ];
               obj [ ("type", str "summary"); ("summary", str "sum") ];
             ])
        ();
      pl ~finish:"stop" ();
      "[DONE]";
    ];
  run_steps "reasoning-details-hide" (P.create_parser ())
    [
      pl ~reasoning_content:"scalar" ();
      pl
        ~details:
          (arr
             [
               obj [ ("type", str "summary"); ("summary", str "hidden") ];
               obj [ ("type", str "reasoning.summary"); ("summary", str "shown") ];
               obj [ ("type", str "reasoning.text"); ("text", str "t") ];
             ])
        ();
      pl ~finish:"stop" ();
      "[DONE]";
    ];
  run_steps "reasoning-details-beats-scalar" (P.create_parser ())
    [
      pl ~reasoning_content:"scalar"
        ~details:(arr [ obj [ ("type", str "reasoning.text"); ("text", str "detail") ] ])
        ();
      pl ~finish:"stop" ();
      "[DONE]";
    ];
  run_steps "refusal" (P.create_parser ())
    [ pl ~refusal:"I cannot" (); pl ~finish:"stop" (); "[DONE]" ];
  run_steps "refusal-length" (P.create_parser ())
    [ pl ~refusal:"no" (); pl ~finish:"length" (); "[DONE]" ];
  run_steps "refusal-after-text" (P.create_parser ())
    [ pl ~content:"part" (); pl ~refusal:"no" (); pl ~finish:"stop" (); "[DONE]" ];
  run_steps "tool-basic" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{\"a\":" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~args:"1}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-stop-becomes-toolcalls" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      pl ~finish:"stop" ();
      "[DONE]";
    ];
  run_steps "tool-late-identity" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~args:"{\"a\"" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~name:"f" ~args:":1}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-name-late-args-buffered" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~args:"{\"a\":1}" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~name:"f" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-no-index-single" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~id:"c1" ~name:"f" ~args:"{" () ] ();
      pl ~tool_calls:[ tc ~args:"}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-no-index-batch" (P.create_parser ())
    [
      pl
        ~tool_calls:
          [
            tc ~id:"c1" ~name:"f" ~args:"{}" ();
            tc ~id:"c2" ~name:"g" ~args:"{\"x\":2}" ();
          ]
        ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-id-matched" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:5 ~id:"c1" ~name:"f" ~args:"{" () ] ();
      pl ~tool_calls:[ tc ~id:"c1" ~args:"}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-new-id-occupied" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      pl ~tool_calls:[ tc ~id:"c2" ~name:"g" ~args:"{}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-sorted-finish" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:2 ~id:"c3" ~name:"h" ~args:"{}" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      pl ~tool_calls:[ tc ~index:1 ~id:"c2" ~name:"g" ~args:"{}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-negative-index" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:(-1) ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~id:"c2" ~name:"g" ~args:"{}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-float-index" (P.create_parser ())
    [
      j
        (obj
           [
             ( "choices",
               arr
                 [
                   obj
                     [
                       ( "delta",
                         obj
                           [
                             ( "tool_calls",
                               arr
                                 [
                                   obj
                                     [
                                       ("index", flt 1.9);
                                       ("id", str "c1");
                                       ( "function",
                                         obj
                                           [
                                             ("name", str "f");
                                             ("arguments", str "{}");
                                           ] );
                                     ];
                                 ] );
                           ] );
                     ];
                 ] );
           ]);
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-malformed" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{bad json" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-empty-input" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-ws-input" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"  \n " () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-input-kinds" (P.create_parser ())
    [
      pl
        ~tool_calls:
          [
            tc ~index:0 ~id:"c1" ~name:"f" ~args:"[1,2.5,\"x\"]" ();
            tc ~index:1 ~id:"c2" ~name:"g" ~args:"42" ();
            tc ~index:2 ~id:"c3" ~name:"h" ~args:"\"str\"" ();
            tc ~index:3 ~id:"c4" ~name:"i" ~args:"null" ();
            tc ~index:4 ~id:"c5" ~name:"j" ~args:"1e3" ();
            tc ~index:5 ~id:"c6" ~name:"k" ~args:"9007199254740993" ();
            tc ~index:6 ~id:"c7" ~name:"l" ~args:"99999999999999999999999" ();
            tc ~index:7 ~id:"c8" ~name:"m" ~args:"{\"a\":1,}" ();
            tc ~index:8 ~id:"c9" ~name:"n" ~args:"/*c*/{\"a\":1}" ();
            tc ~index:9 ~id:"c10" ~name:"o" ~args:"true" ();
          ]
        ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-missing-id" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~name:"f" ~args:"{}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-missing-name" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~args:"{}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-missing-id-length" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~name:"f" ~args:"{" () ] ();
      pl ~finish:"length" ();
      "[DONE]";
    ];
  run_steps "tool-dropped-content-filter" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      pl ~finish:"content_filter" ();
      "[DONE]";
    ];
  run_steps "tool-empty-id-ignored" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"" ~name:"f" ~args:"{}" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "tool-id-first-wins" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~id:"c2" ~name:"g" ~args:"}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "finish-reasons" (P.create_parser ())
    [ pl ~finish:"function_call" (); "[DONE]" ];
  run_steps "finish-end" (P.create_parser ()) [ pl ~finish:"end" (); "[DONE]" ];
  run_steps "finish-sensitive" (P.create_parser ())
    [ pl ~finish:"sensitive" (); "[DONE]" ];
  run_steps "finish-context-window" (P.create_parser ())
    [ pl ~finish:"model_context_window_exceeded" (); "[DONE]" ];
  run_steps "finish-error" (P.create_parser ()) [ pl ~finish:"error" (); "[DONE]" ];
  run_steps "finish-network-error" (P.create_parser ())
    [ pl ~finish:"network_error" (); "[DONE]" ];
  run_steps "finish-unknown" (P.create_parser ()) [ pl ~finish:"weird" (); "[DONE]" ];
  run_steps "finish-native" (P.create_parser ())
    [ pl ~finish:"stop" ~native_finish:"eos" (); "[DONE]" ];
  run_steps "finish-twice" (P.create_parser ())
    [ pl ~finish:"length" (); pl ~finish:"stop" (); "[DONE]" ];
  run_steps "content-after-finish-tool" (P.create_parser ())
    [
      pl ~finish:"stop" ();
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      "[DONE]";
    ];
  run_steps "content-after-finish-empty-tool" (P.create_parser ())
    [
      pl ~finish:"stop" ();
      pl ~tool_calls:[ tc ~index:0 () ] ();
      "[DONE]";
    ];
  run_steps "content-after-finish-text" (P.create_parser ())
    [ pl ~finish:"stop" (); pl ~content:"late" (); "[DONE]" ];
  run_steps "usage-top" (P.create_parser ())
    [ pl ~content:"x" ~finish:"stop" ~usage:usage1 (); "[DONE]" ];
  run_steps "usage-choice" (P.create_parser ())
    [ pl ~finish:"stop" ~choice_usage:usage1 (); "[DONE]" ];
  run_steps "usage-top-beats-choice" (P.create_parser ())
    [
      pl ~finish:"stop" ~usage:(obj [ ("prompt_tokens", int 1) ])
        ~choice_usage:(obj [ ("prompt_tokens", int 2) ]) ();
      "[DONE]";
    ];
  run_steps "usage-updates" (P.create_parser ())
    [
      pl ~content:"x" ~usage:(obj [ ("prompt_tokens", int 1) ]) ();
      pl ~content:"y" ();
      pl ~finish:"stop" ~usage:(obj [ ("prompt_tokens", int 9); ("completion_tokens", int 3) ]) ();
      "[DONE]";
    ];
  run_steps "usage-only-payload" (P.create_parser ())
    [
      pl ~finish:"stop" ();
      j (obj [ ("usage", usage1) ]);
      "[DONE]";
    ];
  run_steps "error-object" (P.create_parser ())
    [ j (obj [ ("error", obj [ ("message", str "boom"); ("code", str "server_error") ]) ]) ];
  run_steps "error-code-int" (P.create_parser ())
    [ j (obj [ ("error", obj [ ("message", str "limited"); ("code", int 429) ]) ]) ];
  run_steps "error-code-float" (P.create_parser ())
    [ j (obj [ ("error", obj [ ("message", str "limited"); ("code", flt 429.7) ]) ]) ];
  run_steps "error-empty" (P.create_parser ()) [ j (obj [ ("error", obj []) ]) ];
  run_steps "error-string" (P.create_parser ()) [ j (obj [ ("error", str "oops") ]) ];
  run_steps "error-null" (P.create_parser ())
    [ j (obj [ ("error", M.Null); ("choices", arr [ obj [ ("delta", obj [ ("content", str "x") ]); ("finish_reason", str "stop") ] ]) ]); "[DONE]" ];
  run_steps "invalid-json" (P.create_parser ()) [ "{not json" ];
  run_steps "payload-null" (P.create_parser ()) [ "null"; "[DONE]" ];
  run_steps "payload-array" (P.create_parser ()) [ "[]"; "[DONE]" ];
  run_steps "payload-number" (P.create_parser ()) [ "42"; "[DONE]" ];
  run_steps "payload-string" (P.create_parser ()) [ "\"hi\""; "[DONE]" ];
  run_steps "choices-empty" (P.create_parser ())
    [ j (obj [ ("choices", arr []) ]); "[DONE]" ];
  run_steps "choices-nonarray" (P.create_parser ())
    [ j (obj [ ("choices", obj []) ]); "[DONE]" ];
  run_steps "no-delta" (P.create_parser ()) [ pl ~delta:false ~finish:"stop" (); "[DONE]" ];
  run_steps "delta-null" (P.create_parser ())
    [
      j (obj [ ("choices", arr [ obj [ ("delta", M.Null); ("finish_reason", str "stop") ] ]) ]);
      "[DONE]";
    ];
  run_steps "content-nonstring" (P.create_parser ())
    [
      j (obj [ ("choices", arr [ obj [ ("delta", obj [ ("content", int 3) ]); ("finish_reason", str "stop") ] ]) ]);
      "[DONE]";
    ];
  run_steps "content-empty" (P.create_parser ())
    [ pl ~content:"" (); pl ~finish:"stop" (); "[DONE]" ];
  run_steps "two-choices" (P.create_parser ())
    [
      j
        (obj
           [
             ( "choices",
               arr
                 [
                   obj [ ("delta", obj [ ("content", str "first") ]) ];
                   obj [ ("delta", obj [ ("content", str "second") ]) ];
                 ] );
           ]);
      pl ~finish:"stop" ();
      "[DONE]";
    ];
  run_steps "include-raw" (P.create_parser ~include_raw:true ())
    [ pl ~content:"x" (); pl ~finish:"stop" (); "[DONE]" ];
  run_steps "include-raw-invalid" (P.create_parser ~include_raw:true ()) [ "{bad" ];
  run_steps "include-raw-done-only" (P.create_parser ~include_raw:true ()) [ "[DONE]" ];
  run_steps "step-after-done" (P.create_parser ())
    [
      pl ~content:"x" (); pl ~finish:"stop" (); "[DONE]";
      pl ~content:"again" (); "[DONE]";
    ];
  run_steps "reasoning-and-tools-order" (P.create_parser ())
    [
      pl ~reasoning_content:"think" ();
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"f" ~args:"{}" () ] ();
      pl ~content:"text" ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "dup-id-matched" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"dup" ~name:"f" ~args:"{" () ] ();
      pl ~tool_calls:[ tc ~index:1 ~id:"dup" ~name:"g" ~args:"{" () ] ();
      pl ~tool_calls:[ tc ~id:"dup" ~args:"}" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];

  case "parser-custom";
  let custom_text_tools =
    P.custom_tools [ tool_ff "cf" schema_text (Ai_freeform.Text None) ] [ "text" ]
  in
  let custom_opts_tools =
    P.custom_tools
      [ tool_ff "cf" schema_two (Ai_freeform.Text (Some "code")) ]
      [ "text"; "lark" ]
  in
  run_steps "custom-basic"
    (P.create_parser ~custom_tools:custom_text_tools ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"raw " () ] ();
      pl ~tool_calls:[ tc ~index:0 ~custom_input:"text" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-escapes"
    (P.create_parser ~custom_tools:custom_text_tools ())
    [
      pl
        ~tool_calls:
          [ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"a\"b\\c\nd\x01\xc3\xa9" () ]
        ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-opts-header"
    (P.create_parser ~custom_tools:custom_opts_tools ())
    [
      pl
        ~tool_calls:
          [
            tc ~index:0 ~id:"c1" ~custom_name:"cf"
              ~custom_input:"// @options: {\"lang\":\"py\"}\nprint(1)" ();
          ]
        ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-opts-header-bad"
    (P.create_parser ~custom_tools:custom_opts_tools ())
    [
      pl
        ~tool_calls:
          [
            tc ~index:0 ~id:"c1" ~custom_name:"cf"
              ~custom_input:"// @options: notjson\nprint(1)" ();
          ]
        ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-opts-header-nonobj"
    (P.create_parser ~custom_tools:custom_opts_tools ())
    [
      pl
        ~tool_calls:
          [
            tc ~index:0 ~id:"c1" ~custom_name:"cf"
              ~custom_input:"// @options: [1,2]\nprint(1)" ();
          ]
        ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-opts-noheader"
    (P.create_parser ~custom_tools:custom_opts_tools ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"print(1)" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-undeclared" (P.create_parser ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"hello" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-metadata-key"
    (P.create_parser ~metadata_key:"openrouter" ~custom_tools:custom_opts_tools ())
    [
      pl
        ~tool_calls:
          [
            tc ~index:0 ~id:"c1" ~custom_name:"cf"
              ~custom_input:"// @options: {\"lang\":\"js\"}\ncode" ();
          ]
        ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-then-function-same-index"
    (P.create_parser ~custom_tools:custom_text_tools ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"ab" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~args:"cd" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "function-then-custom-same-index"
    (P.create_parser ~custom_tools:custom_text_tools ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~name:"cf" ~args:"{\"input\":\"ab" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~custom_input:"cd" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-empty-input"
    (P.create_parser ~custom_tools:custom_text_tools ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-name-from-function-empty"
    (P.create_parser ~custom_tools:custom_text_tools ())
    [
      j
        (obj
           [
             ( "choices",
               arr
                 [
                   obj
                     [
                       ( "delta",
                         obj
                           [
                             ( "tool_calls",
                               arr
                                 [
                                   obj
                                     [
                                       ("index", int 0);
                                       ("id", str "c1");
                                       ("function", obj [ ("name", str "") ]);
                                       ( "custom",
                                         obj
                                           [
                                             ("name", str "cf");
                                             ("input", str "x");
                                           ] );
                                     ];
                                 ] );
                           ] );
                     ];
                 ] );
           ]);
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];
  run_steps "custom-split-unicode"
    (P.create_parser ~custom_tools:custom_text_tools ())
    [
      pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"\xc3" () ] ();
      pl ~tool_calls:[ tc ~index:0 ~custom_input:"\xa9" () ] ();
      pl ~finish:"tool_calls" ();
      "[DONE]";
    ];

  case "parse_sse";
  let ps label ?metadata_key ?require_finish_reason ?include_raw ?custom_tools body =
    line
      (label ^ " "
      ^ render_result
          (P.parse_sse ?metadata_key ?require_finish_reason ?include_raw
             ?custom_tools body))
  in
  let ev payload = "data: " ^ payload ^ "\n\n" in
  ps "basic" (ev (pl ~content:"hi" ()) ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "crlf"
    ("data: " ^ pl ~content:"hi" () ^ "\r\n\r\n" ^ "data: "
   ^ pl ~finish:"stop" () ^ "\r\n\r\n" ^ "data: [DONE]\r\n\r\n");
  ps "no-done" (ev (pl ~content:"hi" ()) ^ ev (pl ~finish:"stop" ()));
  ps "no-finish" (ev (pl ~content:"hi" ()));
  ps "no-finish-norequire" ~require_finish_reason:false (ev (pl ~content:"hi" ()));
  ps "empty" "";
  ps "only-done" (ev "[DONE]");
  ps "comments" (": keepalive\n\n" ^ ev (pl ~content:"x" ()) ^ ": ping\n" ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "keepalive-data" (ev ": keepalive" ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "null-data" (ev "null" ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "event-lines" ("event: message\ndata: " ^ pl ~content:"x" () ^ "\n\nevent: other\ndata: " ^ pl ~finish:"stop" () ^ "\n\ndata: [DONE]\n\n");
  ps "multi-data-lines"
    ("data: {\"choices\":[{\"delta\":{\"content\":\"a\"},\n"
   ^ "data: \"finish_reason\":\"stop\"}]}\n\n" ^ ev "[DONE]");
  ps "data-no-space" ("data:" ^ pl ~content:"x" () ^ "\n\ndata:[DONE]\n\n");
  ps "data-extra-space" ("data:  " ^ pl ~content:"x" () ^ "\n\n");
  ps "truncated-event" ("data: " ^ pl ~content:"x" ());
  ps "truncated-after-finish"
    (ev (pl ~finish:"stop" ()) ^ "data: " ^ pl ~content:"late" ());
  ps "bom" ("\xef\xbb\xbf" ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "after-done" (ev "[DONE]" ^ ev (pl ~content:"late" ()));
  ps "error-mid" (ev (pl ~content:"x" ()) ^ ev (j (obj [ ("error", obj [ ("message", str "boom") ]) ])) ^ ev (pl ~content:"y" ()));
  ps "invalid-mid" (ev (pl ~content:"x" ()) ^ ev "{bad" ^ ev (pl ~content:"y" ()));
  ps "terminal-type-error"
    (ev (j (obj [ ("type", str "error"); ("error", obj [ ("message", str "t") ]) ])) ^ ev (pl ~content:"y" ()));
  ps "terminal-quoted-notype"
    (ev (j (obj [ ("note", str "\"error\"") ])) ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "include-raw" ~include_raw:true (ev (pl ~content:"x" ()) ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "custom-tools" ~custom_tools:custom_text_tools
    (ev (pl ~tool_calls:[ tc ~index:0 ~id:"c1" ~custom_name:"cf" ~custom_input:"raw" () ] ())
   ^ ev (pl ~finish:"tool_calls" ()) ^ ev "[DONE]");
  ps "metadata-key" ~metadata_key:"mk" ~custom_tools:custom_opts_tools
    (ev
       (pl
          ~tool_calls:
            [
              tc ~index:0 ~id:"c1" ~custom_name:"cf"
                ~custom_input:"// @options: {\"lang\":\"py\"}\nx" ();
            ]
          ())
   ^ ev (pl ~finish:"tool_calls" ()) ^ ev "[DONE]");
  ps "bare-data-field" ("data\n\n" ^ ev (pl ~finish:"stop" ()) ^ ev "[DONE]");
  ps "unknown-field" ("retry: 100\nid: 5\ndata: " ^ pl ~finish:"stop" () ^ "\n\ndata: [DONE]\n\n");
  ps "cr-only" ("data: " ^ pl ~content:"x" () ^ "\r\rdata: " ^ pl ~finish:"stop" () ^ "\r\r");
  ps "mixed-endings"
    ("data: " ^ pl ~content:"x" () ^ "\n\r\ndata: " ^ pl ~finish:"stop" () ^ "\r\n\n");
  let big_line = String.make (64 * 1024 * 1024 + 1) 'a' in
  ps "line-too-long" ("data: " ^ big_line ^ "\n\n");
  let chunk = String.make (40 * 1024 * 1024) 'b' in
  ps "event-too-big" ("data: " ^ chunk ^ "\ndata: " ^ chunk ^ "\n\n");
  ps "line-at-cap" ("data: " ^ String.make (64 * 1024 * 1024 - 6) 'c' ^ "\n\n");
  line "DONE"
