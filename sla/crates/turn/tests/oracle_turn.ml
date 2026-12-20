(* Differential oracle for turn: drives the real lib/turn.ml
   (oracle_src/turn.ml, verbatim) with the same cases and
   canonical lines as turn_harness.sla. The clock is seamed
   through Message.set_now_ms (oracle_src/message.ml). *)

let esc s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 || Char.code c >= 0x7f ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let hex16 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let opt_bits = function None -> "-" | Some f -> hex16 f

let opt_str = function None -> "-" | Some s -> esc s

let opt_bool = function
  | None -> "-"
  | Some b -> if b then "true" else "false"

let opt_int = function None -> "-" | Some i -> string_of_int i

let opt_i64 = function None -> "-" | Some i -> Int64.to_string i

let rec json_canon = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i:" ^ string_of_int i
  | Message.Float f -> "f:" ^ hex16 f
  | Message.String s -> "s:" ^ esc s
  | Message.Array items ->
      "a:[" ^ String.concat "," (List.map json_canon items) ^ "]"
  | Message.Object fields -> "o:{" ^ fields_canon fields ^ "}"

and fields_canon fields =
  String.concat ","
    (List.map (fun (k, v) -> esc k ^ ":" ^ json_canon v) fields)

let opt_fields = function
  | None -> "-"
  | Some fields -> "{" ^ fields_canon fields ^ "}"

let usage_canon (u : Turn.usage) =
  Printf.sprintf
    "u[ctx=%s in=%s out=%s nc=%s cr=%s cw=%s rs=%s tot=%s cost=%s src=%s]"
    (opt_bits u.contextTokens) (opt_bits u.inputTokens)
    (opt_bits u.outputTokens) (opt_bits u.nonCachedInputTokens)
    (opt_bits u.cacheReadInputTokens) (opt_bits u.cacheWriteInputTokens)
    (opt_bits u.reasoningTokens) (opt_bits u.totalTokens)
    (opt_bits u.cost_usd) (opt_str u.cost_source)

let opt_usage = function None -> "-" | Some u -> usage_canon u

let finish_canon (f : Turn.finish_details) =
  Printf.sprintf "fin[%s detail=%s raw=%s]"
    (Turn.finish_reason_to_string f.reason)
    (opt_str f.detail) (opt_str f.raw)

let tokens_canon (t : Message.tokens) =
  Printf.sprintf "tok[in=%s out=%s rs=%s cr=%s cw=%s]" (hex16 t.input)
    (hex16 t.output) (hex16 t.reasoning) (hex16 t.cache_read)
    (hex16 t.cache_write)

let event_canon ev =
  let head = Turn.event_type ev ^ "|" in
  match ev with
  | Turn.Step_start { index } -> head ^ "idx=" ^ string_of_int index
  | Turn.Text_start { id; native } ->
      head ^ "id=" ^ esc id ^ "|nat=" ^ opt_fields native
  | Turn.Text_delta { id; text; native } ->
      head ^ "id=" ^ esc id ^ "|text=" ^ esc text ^ "|nat="
      ^ opt_fields native
  | Turn.Text_end { id; text; native } ->
      head ^ "id=" ^ esc id ^ "|text=" ^ opt_str text ^ "|nat="
      ^ opt_fields native
  | Turn.Reasoning_start { id; native } ->
      head ^ "id=" ^ esc id ^ "|nat=" ^ opt_fields native
  | Turn.Reasoning_delta { id; text; native } ->
      head ^ "id=" ^ esc id ^ "|text=" ^ esc text ^ "|nat="
      ^ opt_fields native
  | Turn.Reasoning_end { id; text; native } ->
      head ^ "id=" ^ esc id ^ "|text=" ^ opt_str text ^ "|nat="
      ^ opt_fields native
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native } ->
      head ^ "id=" ^ esc id ^ "|name=" ^ esc name ^ "|ns="
      ^ opt_str namespace ^ "|pe=" ^ opt_bool providerExecuted ^ "|nat="
      ^ opt_fields native
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      head ^ "id=" ^ esc id ^ "|name=" ^ esc name ^ "|ns="
      ^ opt_str namespace ^ "|text=" ^ esc text
  | Turn.Tool_input_end { id; name; namespace; native } ->
      head ^ "id=" ^ esc id ^ "|name=" ^ esc name ^ "|ns="
      ^ opt_str namespace ^ "|nat=" ^ opt_fields native
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      head ^ "id=" ^ esc id ^ "|name=" ^ esc name ^ "|ns="
      ^ opt_str namespace ^ "|raw=" ^ esc raw
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      head ^ "id=" ^ esc id ^ "|name=" ^ esc name ^ "|ns="
      ^ opt_str namespace ^ "|input=" ^ json_canon input ^ "|pe="
      ^ opt_bool providerExecuted ^ "|nat=" ^ opt_fields native
  | Turn.Tool_result
      { id; name; namespace; result; providerExecuted; native; metadata } ->
      head ^ "id=" ^ esc id ^ "|name=" ^ esc name ^ "|ns="
      ^ opt_str namespace ^ "|result=" ^ json_canon result ^ "|pe="
      ^ opt_bool providerExecuted ^ "|nat=" ^ opt_fields native ^ "|meta="
      ^ opt_fields metadata
  | Turn.Tool_progress { id; metadata } ->
      head ^ "id=" ^ esc id ^ "|meta={" ^ fields_canon metadata ^ "}"
  | Turn.Step_finish { index; finish; usage; native } ->
      head ^ "idx=" ^ string_of_int index ^ "|" ^ finish_canon finish
      ^ "|usage=" ^ opt_usage usage ^ "|nat=" ^ opt_fields native
  | Turn.Finish { finish; usage; native } ->
      head ^ finish_canon finish ^ "|usage=" ^ opt_usage usage ^ "|nat="
      ^ opt_fields native
  | Turn.Compaction { provider; id; representation } ->
      head ^ "prov=" ^ esc provider ^ "|id=" ^ opt_str id ^ "|repr="
      ^ (match representation with
         | Turn.Encrypted s -> "enc:" ^ esc s
         | Turn.Summary t -> "sum:" ^ opt_str t)
  | Turn.Raw json -> head ^ json_canon json

let opt_event = function None -> "none" | Some ev -> event_canon ev

(* --- Json builders --- *)

let sv s = Message.String s
let iv i = Message.Int i
let bv b = Message.Bool b
let fv text = Message.Float (float_of_string text)
let fbits bits = Message.Float (Int64.float_of_bits bits)
let obj fields = Message.Object fields
let arr items = Message.Array items

let inf_bits = 0x7ff0000000000000L
let ninf_bits = 0xfff0000000000000L
let nan_bits = 0x7ff8000000000000L
let nzero_bits = 0x8000000000000000L
let minsub_bits = 0x0000000000000001L

(* --- finish reason section --- *)

let fr_one s =
  Printf.printf "fr:%s=%s\n" (esc s)
    (Turn.finish_reason_to_string (Turn.finish_reason_of_string s))

let fr_all () =
  List.iter fr_one
    [
      "stop";
      "length";
      "tool-calls";
      "content-filter";
      "error";
      "unknown";
      "STOP";
      "";
      "tool_calls";
      " stop";
      "stop ";
      "tool";
    ];
  List.iteri
    (fun i r ->
      Printf.printf "frv:%d=%s\n" i (Turn.finish_reason_to_string r))
    [
      Turn.Stop;
      Turn.Length;
      Turn.Tool_calls;
      Turn.Content_filter;
      Turn.Error;
      Turn.Unknown;
    ]

(* --- billing section --- *)

let bill_one i cost cop =
  let amount, source = Turn.reported_billing ~cost ~copilot_nano_aiu:cop in
  Printf.printf "bill:%d=%s/%s\n" i (opt_bits amount)
    (match source with None -> "-" | Some s -> s)

let fb text = float_of_string text

let bill_all () =
  bill_one 0 None None;
  bill_one 1 (Some (fb "1.5")) None;
  bill_one 2 (Some (Int64.float_of_bits nzero_bits)) None;
  bill_one 3 (Some (fb "-1")) (Some (fb "2.5e11"));
  bill_one 4 (Some (Int64.float_of_bits inf_bits)) (Some (fb "1e11"));
  bill_one 5 (Some (Int64.float_of_bits nan_bits)) None;
  bill_one 6 None (Some (fb "0"));
  bill_one 7 None (Some (fb "-5"));
  bill_one 8 None (Some (fb "123456789"));
  bill_one 9 (Some (fb "0")) (Some (fb "5e11"));
  bill_one 10 None (Some (Int64.float_of_bits inf_bits));
  bill_one 11 None (Some (fb "1e308"));
  bill_one 12 (Some (Int64.float_of_bits minsub_bits)) None;
  bill_one 13 (Some (Int64.float_of_bits ninf_bits))
    (Some (Int64.float_of_bits nzero_bits));
  bill_one 14 None (Some (Int64.float_of_bits minsub_bits));
  Printf.printf "empty_usage=%s\n" (usage_canon Turn.empty_usage)

(* --- decode section --- *)

let dec i j = Printf.printf "dec:%d=%s\n" i (opt_event (Turn.decode j))

let dec_a () =
  dec 0 (obj [ ("type", sv "step-start") ]);
  dec 1 (obj [ ("type", sv "step-start"); ("index", iv 5) ]);
  dec 2 (obj [ ("type", sv "step-start"); ("index", fv "3.9") ]);
  dec 3 (obj [ ("type", sv "step-start"); ("index", fv "-3.9") ]);
  dec 4 (obj [ ("type", sv "step-start"); ("index", fbits nan_bits) ]);
  dec 5
    (obj [ ("type", sv "step-start"); ("index", fv "4.611686018427388e18") ]);
  dec 6 (obj [ ("type", sv "step-start"); ("index", sv "5") ]);
  dec 7 (obj [ ("type", sv "step-start"); ("index", bv true) ]);
  dec 8 (obj [ ("type", sv "text-start"); ("id", sv "a") ]);
  dec 9 (obj [ ("type", sv "text-start") ]);
  dec 10 (obj [ ("type", sv "text-start"); ("id", iv 5) ]);
  dec 11
    (obj
       [
         ("type", sv "text-start");
         ("id", sv "a");
         ("native", obj [ ("x", iv 1) ]);
       ]);
  dec 12
    (obj
       [
         ("type", sv "text-start");
         ("id", sv "a");
         ("native", arr [ iv 1 ]);
       ]);
  dec 13
    (obj
       [ ("type", sv "text-start"); ("id", sv "a"); ("native", Message.Null) ]);
  dec 14
    (obj
       [ ("type", sv "text-delta"); ("id", sv "a"); ("text", sv "hi") ]);
  dec 15
    (obj [ ("type", sv "text-delta"); ("id", sv "a"); ("text", iv 5) ]);
  dec 16
    (obj [ ("type", sv "text-end"); ("id", sv "a"); ("text", sv "x") ]);
  dec 17 (obj [ ("type", sv "text-end"); ("id", sv "a") ]);
  dec 18
    (obj
       [ ("type", sv "text-end"); ("id", sv "a"); ("text", Message.Null) ]);
  dec 19 (obj [ ("type", sv "text-end"); ("id", sv "a"); ("text", iv 5) ]);
  dec 20
    (obj
       [ ("type", sv "reasoning-delta"); ("id", sv "r"); ("text", sv "th") ]);
  dec 21 (obj [ ("type", sv "reasoning-end"); ("id", sv "r") ]);
  dec 22 (obj [ ("type", sv "reasoning-start"); ("id", sv "r") ])

let dec_b () =
  dec 23
    (obj
       [
         ("type", sv "tool-input-start");
         ("id", sv "t1");
         ("name", sv "read");
         ("namespace", sv "ns");
         ("providerExecuted", bv true);
         ("native", obj [ ("n", iv 1) ]);
       ]);
  dec 24
    (obj
       [
         ("type", sv "tool-input-start");
         ("id", sv "t1");
         ("providerExecuted", sv "yes");
       ]);
  dec 25
    (obj
       [
         ("type", sv "tool-input-start");
         ("id", sv "t1");
         ("providerExecuted", bv false);
       ]);
  dec 26
    (obj
       [
         ("type", sv "tool-input-delta");
         ("id", sv "t1");
         ("name", sv "read");
         ("text", sv "{");
       ]);
  dec 27 (obj [ ("type", sv "tool-input-end"); ("id", sv "t1") ]);
  dec 28
    (obj
       [
         ("type", sv "tool-input-error");
         ("id", sv "t1");
         ("raw", sv "r");
       ]);
  dec 29 (obj [ ("type", sv "tool-input-error"); ("id", sv "t1") ]);
  dec 30
    (obj
       [
         ("type", sv "tool-call");
         ("id", sv "t1");
         ("name", sv "read");
         ("input", obj [ ("a", iv 1) ]);
       ]);
  dec 31 (obj [ ("type", sv "tool-call"); ("id", sv "t1") ]);
  dec 32
    (obj
       [
         ("type", sv "tool-call");
         ("id", sv "t1");
         ("input", arr [ iv 1; iv 2 ]);
       ]);
  dec 33
    (obj
       [
         ("type", sv "tool-result");
         ("id", sv "t1");
         ("result", sv "ok");
         ("metadata", obj [ ("m", iv 1) ]);
       ]);
  dec 34
    (obj
       [
         ("type", sv "tool-result");
         ("id", sv "t1");
         ("metadata", arr [ iv 1 ]);
       ]);
  dec 35 (obj [ ("type", sv "tool-result"); ("id", sv "t1") ]);
  dec 36
    (obj
       [
         ("type", sv "tool-progress");
         ("id", sv "t1");
         ("metadata", obj [ ("a", iv 1) ]);
       ]);
  dec 37
    (obj
       [
         ("type", sv "tool-progress");
         ("id", sv "t1");
         ("metadata", iv 5);
       ]);
  dec 38 (obj [ ("type", sv "tool-progress"); ("id", sv "t1") ])

let dec_c () =
  let full_usage =
    obj
      [
        ("contextTokens", fv "999");
        ("inputTokens", iv 115);
        ("outputTokens", iv 50);
        ("nonCachedInputTokens", iv 100);
        ("cacheReadInputTokens", iv 10);
        ("cacheWriteInputTokens", iv 5);
        ("reasoningTokens", fv "20");
        ("totalTokens", iv 175);
      ]
  in
  dec 39
    (obj
       [
         ("type", sv "step-finish");
         ("index", iv 2);
         ("reason", sv "length");
         ("detail", sv "d");
         ("raw", sv "r");
       ]);
  dec 40 (obj [ ("type", sv "step-finish"); ("usage", full_usage) ]);
  dec 41 (obj [ ("type", sv "step-finish"); ("reason", sv "bogus") ]);
  dec 42 (obj [ ("type", sv "step-finish") ]);
  dec 43 (obj [ ("type", sv "step-finish"); ("usage", iv 5) ]);
  dec 44
    (obj
       [
         ("type", sv "step-finish");
         ( "usage",
           obj
             [
               ( "cost",
                 obj [ ("usd", fv "1.25"); ("source", sv "p") ] );
               ("outputTokens", iv 10);
               ("reasoningTokens", fv "2.5");
               ("inputTokens", iv 3);
             ] );
       ]);
  dec 45
    (obj
       [
         ("type", sv "step-finish");
         ("usage", obj [ ("cost", iv 5) ]);
       ]);
  dec 46
    (obj
       [
         ("type", sv "step-finish");
         ("usage", obj [ ("cost", obj [ ("usd", sv "x") ]) ]);
       ]);
  dec 47
    (obj
       [
         ("type", sv "step-finish");
         ("usage", obj [ ("outputTokens", sv "10") ]);
       ]);
  dec 48 (obj [ ("type", sv "finish"); ("reason", sv "stop") ]);
  dec 49 (obj [ ("type", sv "finish"); ("usage", Message.Null) ]);
  dec 50
    (obj
       [
         ("type", sv "finish");
         ("reason", sv "error");
         ("native", obj []);
       ])

let dec_d () =
  dec 51
    (obj
       [
         ("type", sv "compaction");
         ("provider", sv "p");
         ("encrypted", sv "e");
       ]);
  dec 52
    (obj
       [ ("type", sv "compaction"); ("provider", sv "p"); ("text", sv "t") ]);
  dec 53
    (obj
       [
         ("type", sv "compaction");
         ("provider", sv "p");
         ("text", Message.Null);
       ]);
  dec 54 (obj [ ("type", sv "compaction"); ("provider", sv "p") ]);
  dec 55 (obj [ ("type", sv "compaction"); ("encrypted", sv "e") ]);
  dec 56
    (obj
       [
         ("type", sv "compaction");
         ("provider", sv "p");
         ("encrypted", sv "e");
         ("text", sv "t");
       ]);
  dec 57
    (obj
       [
         ("type", sv "compaction");
         ("provider", sv "p");
         ("encrypted", iv 5);
       ]);
  dec 58
    (obj
       [ ("type", sv "compaction"); ("provider", sv "p"); ("text", iv 5) ]);
  dec 59
    (obj
       [
         ("type", sv "compaction");
         ("provider", sv "p");
         ("id", sv "i1");
         ("text", sv "t");
       ]);
  dec 60
    (obj
       [ ("type", sv "compaction"); ("provider", iv 5); ("text", sv "t") ]);
  dec 61 (obj [ ("type", sv "raw"); ("data", obj [ ("x", iv 1) ]) ]);
  dec 62 (obj [ ("type", sv "raw") ]);
  dec 63 (obj [ ("type", sv "raw"); ("data", sv "s") ]);
  dec 64 (obj [ ("type", sv "bogus") ]);
  dec 65 (obj []);
  dec 66 (obj [ ("type", iv 5) ]);
  dec 67 (arr [ iv 1 ]);
  dec 68 (sv "text-delta");
  dec 69 (iv 42);
  dec 70
    (obj
       [
         ("type", sv "text-delta");
         ("id", sv "first");
         ("id", sv "second");
         ("text", sv "x");
       ]);
  dec 71 (obj [ ("type", sv "Text-Delta") ]);
  dec 72 (obj [ ("type", sv "step-finish"); ("index", fv "-1e30") ]);
  dec 73 (obj [ ("type", sv "step-finish"); ("index", fv "4.7e18") ]);
  dec 74 (obj [ ("type", sv "step-finish"); ("index", fv "4.5e18") ])

let dec_all () =
  dec_a ();
  dec_b ();
  dec_c ();
  dec_d ()

(* --- strict parser section --- *)

let parse i text =
  Printf.printf "parse:%d=%s\n" i
    (match Stream.Json.parse_opt text with
     | Some j -> json_canon j
     | None -> "none")

let pdec i text =
  Printf.printf "pdec:%d=%s\n" i
    (match Stream.Json.parse_opt text with
     | Some j -> opt_event (Turn.decode j)
     | None -> "none")

let parse_nums () =
  parse 0 "0";
  parse 1 "-0";
  parse 2 "+5";
  parse 3 "007";
  parse 4 "5.";
  parse 5 ".5";
  parse 6 "5.e3";
  parse 7 "1e999";
  parse 8 "-1e-999";
  parse 9 "0.1";
  parse 10 "2.5";
  parse 11 "4611686018427387903";
  parse 12 "4611686018427387904";
  parse 13 "-4611686018427387904";
  parse 14 "-4611686018427387905";
  parse 15 "9007199254740993";
  parse 16 "1.7976931348623157e308";
  parse 17 "1.7976931348623159e308";
  parse 18 "2.2250738585072014e-308";
  parse 19 "5e-324";
  parse 20 "2.4703282292062327e-324";
  parse 21 "2.4703282292062328e-324";
  parse 22 "0.30000000000000004";
  parse 23 "123456789012345678901234567890";
  parse 24 "1e-320";
  parse 25 "-0.0";
  parse 26 "0e999";
  parse 27 "5e-1";
  parse 28 " 42 ";
  parse 29 "42x";
  parse 30 "4 2";
  parse 31 "-";
  parse 32 "- 5";
  parse 33 "1e";
  parse 34 "1e+";
  parse 35 ".e5";
  parse 36 "00.5";
  parse 37 "5e007";
  parse 38 "1E5";
  parse 39 "--5";
  parse 40 "5-3";
  parse 41 "1.2.3";
  parse 42 "1e5e6";
  parse 43 "123456789.123456789";
  parse 44 "0.5e-324";
  parse 45 "2.5e-324";
  parse 46 "1.5e-323";
  parse 47 "4.9406564584124654e-324";
  parse 48 "3.141592653589793238462643383279";
  parse 49 "1e100";
  parse 50 "9.99999999999999999999999999999e99"

let parse_strs () =
  parse 51 "\"abc\"";
  parse 52 "\"a\\nb\"";
  parse 53 "\"\\u0041\"";
  parse 54 "\"\\uD83D\\uDE00\"";
  parse 55 "\"\\uD83Dx\"";
  parse 56 "\"\\uDE00\"";
  parse 57 "\"\\uD83D\\u0041\"";
  parse 58 "\"\\u12\"";
  parse 59 "\"\\u12g4\"";
  parse 60 "\"\\u1_23\"";
  parse 61 "\"\\u_123\"";
  parse 62 "\"\\u123_\"";
  parse 63 "\"\\u1__2\"";
  parse 64 "\"a\tb\"";
  parse 65 "\"a\x01b\"";
  parse 66 "\"unterminated";
  parse 67 "\"bad\\xescape\"";
  parse 68 "\"\\ud83d\\ude00\"";
  parse 69 "\"\\uD83D\\uDE0\"";
  parse 70 "\"\\u004\"";
  parse 71 "\"a\\/b\\\\c\\\"d\"";
  parse 72 "\"\\b\\f\\r\\t\"";
  parse 73 "\"\\u0000\"";
  parse 74 "\"\\u001f\"";
  parse 75 "\"\\uD83D\\uD83D\"";
  parse 76 "\"\\uDBFF\\uDFFF\"";
  parse 77 "\"\\uD800\\uDC00\"";
  parse 78 "\"\"";
  parse 79 "\"\\uD83D\""

let parse_structs () =
  parse 80 "{}";
  parse 81 "[]";
  parse 82 "{\"a\":1,\"a\":2}";
  parse 83 "{\"a\"}";
  parse 84 "{a:1}";
  parse 85 "[1,]";
  parse 86 "{\"a\":1,}";
  parse 87 "[1 2]";
  parse 88 "true";
  parse 89 "tru";
  parse 90 "truex";
  parse 91 "null";
  parse 92 "nulL";
  parse 93 "[[[[1]]]]";
  parse 94 "{\"a\":{\"b\":[1,2,{\"c\":null}]}}";
  parse 95 "false";
  parse 96 " [ 1 , 2 ] ";
  parse 97 "";
  parse 98 "   ";
  parse 99 "[[]]";
  parse 100 "{ }";
  parse 101 "[ ]";
  parse 102 "{\"a\":1}extra";
  parse 103 "[[1],[2,3],[]]";
  parse 104 (String.make 512 '[' ^ String.make 512 ']');
  parse 105 (String.make 512 '[' ^ "1" ^ String.make 512 ']');
  parse 106 (String.make 300 '[' ^ "\"x\"" ^ String.make 300 ']');
  parse 107 "[true,false,null,\"s\",1.5,-2]";
  parse 108 "{\"k\":{}}";
  parse 109 "[\"a\",\"b\"]"

let pdec_all () =
  pdec 0 "{\"type\":\"text-delta\",\"id\":\"a\",\"text\":\"hi\"}";
  pdec 1 "{\"type\":\"step-finish\",\"index\":1e2}";
  pdec 2 "{\"type\":\"step-finish\",\"index\":1e30}";
  pdec 3 "{\"type\":\"step-finish\",\"index\":-1e30}";
  pdec 4 "{\"type\":\"step-finish\",\"index\":4.5e18}";
  pdec 5 "{\"type\":\"step-finish\",\"index\":4.7e18}";
  pdec 6
    "{\"type\":\"finish\",\"reason\":\"tool-calls\",\"usage\":{\"outputTokens\":10,\"reasoningTokens\":2.5}}";
  pdec 7
    "{\"type\":\"tool-call\",\"id\":\"t\",\"name\":\"n\",\"input\":{\"a\":[1,2.5]}}";
  pdec 8 "not json";
  pdec 9 "[1,2]";
  pdec 10 "{\"type\":\"compaction\",\"provider\":\"p\",\"text\":null}";
  pdec 11 "{\"type\":\"text-delta\",\"id\":\"a\",\"text\":\"\\uD83D\\uDE00\"}";
  pdec 12 "{\"type\":\"step-start\",\"index\":4611686018427387904}";
  pdec 13 "{\"type\":\"step-start\",\"index\":-4611686018427387904}"

(* --- content canonical --- *)

let tool_content_canon = function
  | Message.ToolText { text } -> "tt[" ^ esc text ^ "]"
  | Message.ToolFile { uri; mime; name } ->
      "tf[uri=" ^ esc uri ^ "|mime=" ^ esc mime ^ "|name=" ^ opt_str name
      ^ "]"

let tool_contents_canon v =
  "[" ^ String.concat "," (List.map tool_content_canon v) ^ "]"

let opt_tool_contents = function
  | None -> "-"
  | Some v -> tool_contents_canon v

let opt_json = function None -> "-" | Some j -> json_canon j

let tool_state_canon = function
  | Message.Streaming { input } -> "streaming[" ^ esc input ^ "]"
  | Message.Running { input; metadata; data } ->
      "running[in={" ^ fields_canon input ^ "}|meta={"
      ^ fields_canon metadata ^ "}|data=" ^ opt_json data ^ "]"
  | Message.Completed { input; content; metadata } ->
      "completed[in={" ^ fields_canon input ^ "}|ct="
      ^ tool_contents_canon content ^ "|meta=" ^ opt_fields metadata ^ "]"
  | Message.Error { input; error; content; metadata } ->
      "error[in={" ^ fields_canon input ^ "}|err=" ^ esc error.type_ ^ "/"
      ^ esc error.message ^ "/" ^ opt_int error.status ^ "/"
      ^ opt_int error.retryAfterMs ^ "|ct=" ^ opt_tool_contents content
      ^ "|meta=" ^ opt_fields metadata ^ "]"

let content_canon = function
  | Message.Text { text; native } ->
      "text[" ^ esc text ^ "|nat=" ^ opt_fields native ^ "]"
  | Message.Reasoning { text; native; time_created; time_completed } ->
      "rsn[" ^ esc text ^ "|nat=" ^ opt_fields native ^ "|tc="
      ^ opt_i64 time_created ^ "|td=" ^ opt_i64 time_completed ^ "]"
  | Message.Compaction_part { provider; id; encrypted; text } ->
      "cmp[prov=" ^ esc provider ^ "|id=" ^ opt_str id ^ "|enc="
      ^ opt_str encrypted ^ "|txt=" ^ opt_str text ^ "]"
  | Message.Tool
      { id; name; executed; native; state; time_created; time_ran; time_completed } ->
      "tool[id=" ^ esc id ^ "|name=" ^ esc name ^ "|ex="
      ^ opt_bool executed ^ "|nat=" ^ opt_fields native ^ "|st="
      ^ tool_state_canon state ^ "|tc=" ^ Int64.to_string time_created
      ^ "|tr=" ^ opt_i64 time_ran ^ "|td=" ^ opt_i64 time_completed ^ "]"

let print_complete prefix = function
  | Stdlib.Error e -> Printf.printf "%serr=%s\n" prefix (esc e)
  | Stdlib.Ok (r : Turn.result) ->
      Printf.printf "%sok\n" prefix;
      List.iteri
        (fun i c -> Printf.printf "%sc:%d=%s\n" prefix i (content_canon c))
        r.content;
      Printf.printf "%susage=%s\n" prefix (opt_usage r.usage);
      Printf.printf "%stok=%s\n" prefix (tokens_canon r.tokens);
      Printf.printf "%sfin=%s\n" prefix (finish_canon r.finish);
      List.iteri
        (fun j (id, name, raw) ->
          Printf.printf "%sinv:%d=%s|%s|%s\n" prefix j (esc id) (esc name)
            (esc raw))
        r.invalid;
      Printf.printf "%stft=%s\n" prefix (opt_i64 r.time_first_token);
      Printf.printf "%sts=%s\n" prefix (opt_i64 r.time_streamed)

(* --- fold driver --- *)

let fold seq jsons =
  let state = Turn.empty () in
  let ev_idx = ref 0 in
  List.iteri
    (fun i j ->
      match Turn.decode j with
      | Some ev ->
          Message.set_now_ms (Int64.of_int (10000 + (!ev_idx * 100)));
          ignore (Turn.reduce state ev);
          Printf.printf "fp:%d:%d=%s\n" seq !ev_idx
            (opt_str (Turn.partial_text state));
          incr ev_idx
      | None -> Printf.printf "fev:%d:%d=none\n" seq i)
    jsons;
  let prefix = Printf.sprintf "fc:%d:" seq in
  Printf.printf "%stext=%s\n" prefix (esc (Turn.text state));
  Printf.printf "%spartial=%s\n" prefix (opt_str (Turn.partial_text state));
  print_complete prefix (Turn.complete state)

(* --- fold event builders --- *)

let ej1 t = obj [ ("type", sv t) ]
let ej_text_start id = obj [ ("type", sv "text-start"); ("id", sv id) ]

let ej_text_delta id text =
  obj [ ("type", sv "text-delta"); ("id", sv id); ("text", sv text) ]

let ej_text_delta_nat id text nat =
  obj
    [
      ("type", sv "text-delta");
      ("id", sv id);
      ("text", sv text);
      ("native", nat);
    ]

let ej_text_end id = obj [ ("type", sv "text-end"); ("id", sv id) ]

let ej_text_end_t id text =
  obj [ ("type", sv "text-end"); ("id", sv id); ("text", sv text) ]

let ej_text_end_nat id nat =
  obj [ ("type", sv "text-end"); ("id", sv id); ("native", nat) ]

let ej_rsn_start id = obj [ ("type", sv "reasoning-start"); ("id", sv id) ]

let ej_rsn_delta id text =
  obj [ ("type", sv "reasoning-delta"); ("id", sv id); ("text", sv text) ]

let ej_rsn_end_t id text =
  obj [ ("type", sv "reasoning-end"); ("id", sv id); ("text", sv text) ]

let ej_step_start idx =
  obj [ ("type", sv "step-start"); ("index", iv idx) ]

let ej_finish reason = obj [ ("type", sv "finish"); ("reason", sv reason) ]

let ej_step_finish reason =
  obj [ ("type", sv "step-finish"); ("reason", sv reason) ]

let ej_step_finish_u reason usage =
  obj
    [ ("type", sv "step-finish"); ("reason", sv reason); ("usage", usage) ]

let ej_finish_u reason usage =
  obj [ ("type", sv "finish"); ("reason", sv reason); ("usage", usage) ]

let ej_ti_start id name =
  obj [ ("type", sv "tool-input-start"); ("id", sv id); ("name", sv name) ]

let ej_ti_delta id name text =
  obj
    [
      ("type", sv "tool-input-delta");
      ("id", sv id);
      ("name", sv name);
      ("text", sv text);
    ]

let ej_ti_error id name raw =
  obj
    [
      ("type", sv "tool-input-error");
      ("id", sv id);
      ("name", sv name);
      ("raw", sv raw);
    ]

let ej_tool_call id name input =
  obj
    [
      ("type", sv "tool-call");
      ("id", sv id);
      ("name", sv name);
      ("input", input);
    ]

let ej_tool_call_nat id name input nat =
  obj
    [
      ("type", sv "tool-call");
      ("id", sv id);
      ("name", sv name);
      ("input", input);
      ("native", nat);
    ]

let ej_tool_result id name result =
  obj
    [
      ("type", sv "tool-result");
      ("id", sv id);
      ("name", sv name);
      ("result", result);
    ]

let ej_tool_result_m id name result meta =
  obj
    [
      ("type", sv "tool-result");
      ("id", sv id);
      ("name", sv name);
      ("result", result);
      ("metadata", meta);
    ]

let ej_tool_result_nm id name result nat meta =
  obj
    [
      ("type", sv "tool-result");
      ("id", sv id);
      ("name", sv name);
      ("result", result);
      ("native", nat);
      ("metadata", meta);
    ]

let ej_tool_progress id meta =
  obj [ ("type", sv "tool-progress"); ("id", sv id); ("metadata", meta) ]

let seq1 =
  [
    ej_text_start "a";
    ej_text_delta "a" "hel";
    ej_text_delta "a" "lo";
    ej_text_end_t "a" "hello!";
    ej_step_finish "stop";
  ]

let seq2 =
  [
    ej_text_delta "a" "x";
    ej_text_delta "a" "y";
    ej_text_end "a";
    ej_finish "stop";
  ]

let seq3 = [ ej_text_end_t "a" "solo"; ej_finish "length" ]

let seq4 =
  [ ej_text_end "a"; ej_text_delta "b" "z"; ej_finish "stop" ]

let seq5 =
  [
    ej_rsn_start "r";
    ej_rsn_delta "r" "th";
    ej_text_delta "a" "hi";
    ej_rsn_delta "r" "ink";
    ej_rsn_end_t "r" "thought";
    ej_text_end "a";
    ej_finish "length";
  ]

let seq6 =
  [
    ej_text_end_t "a" "first";
    ej_text_delta "a" "second";
    ej_text_delta "a" "";
    ej_finish "stop";
  ]

let seq7 =
  [
    obj
      [
        ("type", sv "text-start");
        ("id", sv "a");
        ("native", obj [ ("x", iv 1) ]);
      ];
    ej_text_delta_nat "a" "t" (obj [ ("y", iv 2) ]);
    ej_text_delta "a" "u";
    ej_text_end_nat "a" (obj [ ("z", iv 3) ]);
    ej_finish "stop";
  ]

let seq8 =
  [
    obj
      [
        ("type", sv "tool-input-start");
        ("id", sv "t1");
        ("name", sv "read");
        ("namespace", sv "ns");
        ("providerExecuted", bv true);
        ("native", obj [ ("n", iv 1) ]);
      ];
    ej_ti_delta "t1" "read" "{\"a\"";
    ej_ti_delta "t1" "read" ":1}";
    ej_tool_call "t1" "read" (obj [ ("a", iv 1) ]);
    ej_tool_progress "t1" (obj [ ("p", iv 1) ]);
    ej_tool_result_m "t1" "read" (sv "done") (obj [ ("m", iv 2) ]);
    ej_finish "tool-calls";
  ]

let seq9 =
  [
    ej_tool_call "t1" "f" (obj [ ("a", iv 1) ]);
    ej_tool_result "t1" "f"
      (obj [ ("type", sv "error"); ("value", sv "boom") ]);
    ej_tool_call "t2" "g" (arr [ iv 1; iv 2 ]);
    ej_tool_result "t2" "g"
      (obj
         [ ("type", sv "error"); ("value", obj [ ("code", iv 42) ]) ]);
    ej_tool_call "t3" "h" (obj []);
    ej_tool_result "t3" "h" (obj [ ("type", sv "error") ]);
    ej_tool_call "t4" "i" (obj []);
    ej_tool_result "t4" "i"
      (obj [ ("type", sv "error"); ("value", iv 5) ]);
    ej_tool_call "t5" "j" (obj []);
    ej_tool_result "t5" "j"
      (obj [ ("type", sv "error"); ("value", fv "1.5") ]);
    ej_finish "error";
  ]

let seq10 =
  [
    ej_tool_call_nat "t1" "f" (obj [ ("a", iv 1) ]) (obj [ ("orig", iv 1) ]);
    ej_tool_result "t1" "f"
      (obj
         [
           ("type", sv "json");
           ( "value",
             obj [ ("deep", arr [ iv 1; fv "2.5"; sv "x" ]) ] );
         ]);
    ej_tool_call "t2" "g" (obj []);
    ej_tool_result_nm "t2" "g" (obj [ ("type", sv "json") ])
      (obj [ ("ev", iv 1) ]) (obj [ ("m", iv 9) ]);
    ej_tool_call "t3" "h" (obj []);
    ej_tool_result "t3" "h"
      (obj [ ("type", sv "json"); ("value", sv "str") ]);
    ej_finish "stop";
  ]

let seq11 =
  let items =
    [
      obj [ ("type", sv "text"); ("text", sv "hi") ];
      obj
        [
          ("type", sv "file");
          ("uri", sv "u");
          ("mime", sv "text/plain");
        ];
      obj [ ("type", sv "text") ];
      obj [ ("type", sv "file"); ("uri", sv "u") ];
      obj [ ("type", sv "file"); ("mime", sv "m") ];
      obj [ ("type", sv "other"); ("text", sv "x") ];
      sv "raw";
      obj [ ("type", sv "text"); ("text", iv 5) ];
      obj [ ("type", sv "file"); ("uri", iv 5); ("mime", sv "m") ];
      iv 5;
    ]
  in
  [
    ej_tool_call "t1" "f" (obj []);
    ej_tool_result "t1" "f"
      (obj [ ("type", sv "content"); ("value", arr items) ]);
    ej_tool_call "t2" "g" (obj []);
    ej_tool_result "t2" "g"
      (obj [ ("type", sv "content"); ("value", sv "notarray") ]);
    ej_tool_call "t3" "h" (obj []);
    ej_tool_result "t3" "h" (obj [ ("type", sv "content") ]);
    ej_tool_call "t4" "i" (obj []);
    ej_tool_result "t4" "i"
      (obj [ ("type", sv "weird"); ("value", iv 1) ]);
    ej_tool_call "t5" "j" (obj []);
    ej_tool_result "t5" "j" (iv 42);
    ej_tool_call "t6" "k" (obj []);
    ej_tool_result "t6" "k" Message.Null;
    ej_finish "stop";
  ]

let seq12 =
  [
    ej_tool_result "t9" "orphan" (sv "orphan-result");
    ej_tool_result "t9" "orphan"
      (obj [ ("type", sv "error"); ("value", sv "e2") ]);
    ej_tool_progress "t9" (obj [ ("x", iv 1) ]);
    ej_tool_progress "nope" (obj [ ("x", iv 2) ]);
    ej_finish "stop";
  ]

let seq13 =
  [
    ej_ti_start "t1" "f";
    ej_tool_progress "t1" (obj [ ("p", iv 1) ]);
    ej_tool_call "t1" "f" (obj []);
    ej_tool_progress "t1" (obj [ ("p", iv 2) ]);
    ej_tool_progress "t1" (obj [ ("p", iv 3); ("q", iv 4) ]);
    ej_finish "stop";
  ]

let seq14 =
  [
    ej_text_delta "a" "step1";
    ej_step_finish_u "stop" (obj [ ("outputTokens", iv 5) ]);
    ej_step_start 1;
    ej_text_delta "b" "step2";
    ej_finish "stop";
  ]

let seq15 =
  [
    ej_step_start 0;
    ej_text_delta "a" "x";
    ej_step_start 1;
    ej_text_delta "a" "y";
    ej_finish "stop";
  ]

let seq16 = [ ej_step_start 0; ej1 "raw" ]

let seq17 =
  [
    ej_ti_error "t1" "f" "{bad";
    ej_ti_error "t2" "g" "";
    ej_finish "stop";
  ]

let seq18 =
  let u1 =
    obj
      [
        ("contextTokens", iv 999);
        ("inputTokens", iv 115);
        ("outputTokens", iv 50);
        ("nonCachedInputTokens", iv 100);
        ("cacheReadInputTokens", iv 10);
        ("cacheWriteInputTokens", iv 5);
        ("reasoningTokens", iv 20);
        ("totalTokens", iv 175);
      ]
  in
  [
    ej_step_finish_u "stop" u1;
    ej_finish_u "stop" (obj [ ("outputTokens", iv 7) ]);
  ]

let seq19 =
  [
    ej_step_finish_u "stop" (obj [ ("outputTokens", iv 9) ]);
    ej_finish "length";
  ]

let seq20 =
  [
    ej_step_finish_u "stop"
      (obj [ ("outputTokens", fv "-5"); ("reasoningTokens", iv 3) ]);
    ej_finish_u "stop"
      (obj [ ("outputTokens", fv "2.5"); ("reasoningTokens", iv 5) ]);
  ]

let seq21 =
  [
    ej_step_finish_u "stop"
      (obj
         [
           ("outputTokens", fbits inf_bits);
           ("reasoningTokens", fbits inf_bits);
         ]);
    ej_finish_u "stop"
      (obj
         [ ("outputTokens", iv 10); ("reasoningTokens", fbits nan_bits) ]);
  ]

let seq22 = [ ej_text_delta "a" "x" ]

let seq23 =
  [
    obj [ ("type", sv "raw"); ("data", iv 1) ];
    obj
      [
        ("type", sv "compaction");
        ("provider", sv "p");
        ("text", sv "sum");
      ];
    ej_finish "stop";
  ]

let seq24 =
  [
    ej_ti_delta "t1" "f" "";
    ej_text_delta "a" "";
    ej_rsn_delta "r" "r";
    ej_finish "stop";
  ]

let seq25 =
  [
    ej_rsn_delta "r" "R";
    ej_text_delta "a" "A";
    ej_tool_call "t" "f" (obj []);
    ej_text_delta "b" "B";
    ej_finish "stop";
  ]

let seq26 =
  [
    ej_text_delta "a" "one";
    ej_step_finish "stop";
    ej_step_start 1;
    ej_text_delta "a" "two";
    ej_finish "stop";
  ]

let seq27 =
  [
    ej_ti_start "t" "f";
    ej_ti_delta "t" "f" "ab";
    ej_ti_start "t" "f";
    ej_ti_delta "t" "f" "c";
    ej_finish "stop";
  ]

let seq28 = [ ej_ti_delta "t9" "zz-tool" "zz"; ej_finish "stop" ]

let seq29 =
  [
    ej_text_delta "a" "x";
    ej_text_end_nat "a" (obj [ ("n", iv 1) ]);
    obj
      [
        ("type", sv "step-finish");
        ("reason", sv "content-filter");
        ("detail", sv "d");
        ("raw", sv "r");
      ];
  ]

let seq30 =
  [ ej_text_delta "x" "T"; ej_rsn_delta "x" "R"; ej_finish "stop" ]

let fold_all () =
  fold 1 seq1;
  fold 2 seq2;
  fold 3 seq3;
  fold 4 seq4;
  fold 5 seq5;
  fold 6 seq6;
  fold 7 seq7;
  fold 8 seq8;
  fold 9 seq9;
  fold 10 seq10;
  fold 11 seq11;
  fold 12 seq12;
  fold 13 seq13;
  fold 14 seq14;
  fold 15 seq15;
  fold 16 seq16;
  fold 17 seq17;
  fold 18 seq18;
  fold 19 seq19;
  fold 20 seq20;
  fold 21 seq21;
  fold 22 seq22;
  fold 23 seq23;
  fold 24 seq24;
  fold 25 seq25;
  fold 26 seq26;
  fold 27 seq27;
  fold 28 seq28;
  fold 29 seq29;
  fold 30 seq30

(* --- raw frames section --- *)

let wr_one i payload =
  Printf.printf "wr:%d=%s\n" i (event_canon (Turn.raw_of_payload payload))

let events_join events =
  "[" ^ String.concat ";" (List.map event_canon events) ^ "]"

let ww_one i include_raw payload result =
  Printf.printf "ww:%d=%s\n" i
    (match Turn.with_raw include_raw payload result with
     | Stdlib.Ok events -> "ok" ^ events_join events
     | Stdlib.Error e -> "err:" ^ esc e)

let wr_all () =
  wr_one 0 "{\"a\":1}";
  wr_one 1 "[DONE]";
  wr_one 2 "not json";
  wr_one 3 "42";
  wr_one 4 "";
  wr_one 5 " null ";
  wr_one 6 "[1,2]";
  let evs =
    [ Turn.Text_delta { id = "a"; text = "hi"; native = None } ]
  in
  ww_one 0 true "{\"x\":1}" (Stdlib.Ok evs);
  ww_one 1 false "{\"x\":1}" (Stdlib.Ok evs);
  ww_one 2 true "{\"x\":1}" (Stdlib.Error "boom");
  ww_one 3 false "{\"x\":1}" (Stdlib.Error "boom");
  ww_one 4 true "[DONE]" (Stdlib.Ok [])

(* --- SSE section --- *)

let sse i include_done body =
  Message.set_now_ms 777000L;
  let prefix = Printf.sprintf "sse:%d:" i in
  match Turn.of_sse ~include_done body with
  | result -> print_complete prefix result
  | exception Stream.Framing_error msg ->
      Printf.printf "%sframing=%s\n" prefix (esc msg)

let p_delta = "{\"type\":\"text-delta\",\"id\":\"a\",\"text\":\"hi\"}"
let p_finish = "{\"type\":\"finish\",\"reason\":\"stop\"}"
let data payload = "data: " ^ payload ^ "\n\n"

let sse_a () =
  sse 0 false (data p_delta ^ data p_finish);
  sse 1 false (data p_delta ^ data "[DONE]" ^ data p_finish);
  sse 2 true (data p_delta ^ data "[DONE]" ^ data p_finish);
  sse 3 false
    (data p_delta ^ data "{\"type\":\"response.completed\"}" ^ data p_finish);
  sse 4 false (data p_delta ^ data "{\"type\":\"error\"}" ^ data p_finish);
  sse 5 false (data p_delta ^ data "{\"type\":\"message-end\"}" ^ data p_finish);
  sse 6 false
    (data p_delta
     ^ data
         "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"done\"}}"
     ^ data p_finish);
  sse 7 false
    (data p_delta
     ^ data
         "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}"
     ^ data p_finish);
  sse 8 false
    (data p_delta ^ data "{\"event_type\":\"interaction.completed\"}"
     ^ data p_finish);
  sse 9 false
    (data
       "{\"type\":\"text-delta\",\"id\":\"a\",\"text\":\"hi\",\"meta\":{\"error\":1}}"
     ^ data p_delta ^ data p_finish)

let sse_b () =
  sse 10 false
    ("data: {\"type\":\"text-delta\",\ndata: \"id\":\"a\",\"text\":\"hi\"}\n\n"
     ^ data p_finish);
  sse 11 false (": ping\n\n" ^ data p_delta ^ data p_finish);
  sse 12 false ("event: foo\n" ^ data p_delta ^ data p_finish);
  sse 13 false ("retry: 100\n\n" ^ data p_delta ^ data p_finish);
  sse 14 false ("data\n\n" ^ data p_delta ^ data p_finish);
  sse 15 false ("data:\n\n" ^ data p_delta ^ data p_finish);
  sse 16 false ("data: \n\n" ^ data p_delta ^ data p_finish);
  sse 17 false ("data:  x\n\n" ^ data p_delta ^ data p_finish);
  sse 18 false ("data:" ^ p_delta ^ "\n\n" ^ data p_finish);
  sse 19 false ("data: null\n\ndata: : keepalive\n\n" ^ data p_finish);
  sse 20 false ("data: nullx\n\n" ^ data p_delta ^ data p_finish);
  sse 21 false (data "{\"type\":\"future-thing\"}" ^ data p_delta ^ data p_finish);
  sse 22 false ("data: {oops}\n\n" ^ data p_delta ^ data p_finish)

let sse_c () =
  sse 23 false
    ("data: " ^ p_delta ^ "\r\n\r\n" ^ "data: " ^ p_finish ^ "\r\n\r\n");
  sse 24 false ("data: " ^ p_delta ^ "\r\r" ^ "data: " ^ p_finish ^ "\r\r");
  sse 25 false ("data: " ^ p_delta ^ "\r");
  sse 26 false (data p_delta ^ "data: " ^ p_finish ^ "\r");
  sse 27 false ("data: " ^ p_delta ^ "\n");
  sse 28 false ("data: " ^ p_delta);
  sse 29 false "";
  sse 30 false "\n\n\n";
  sse 31 true (data "[DONE]");
  sse 32 false
    (data
       "{\"type\":\"step-finish\",\"reason\":\"stop\",\"usage\":{\"outputTokens\":10,\"reasoningTokens\":3}}")

let sse_d () =
  sse 33 false ("\xef\xbb\xbf" ^ data p_delta ^ data p_finish);
  sse 34 false "\xef\xbb\xbf";
  sse 35 false "\xef\xbb";
  sse 36 false ("\xef\xbbX" ^ data p_delta ^ data p_finish);
  sse 37 false
    (data p_delta ^ data p_finish
     ^ data "{\"type\":\"text-delta\",\"id\":\"b\",\"text\":\"more\"}"
     ^ data "{\"type\":\"finish\",\"reason\":\"length\"}");
  sse 38 false
    (data p_delta
     ^ data "{\"type\":\"step-finish\",\"reason\":\"stop\"}"
     ^ data "{\"type\":\"step-start\",\"index\":1}"
     ^ data "{\"type\":\"text-delta\",\"id\":\"b\",\"text\":\"two\"}"
     ^ data p_finish);
  sse 39 false ("data:  " ^ p_delta ^ "\n\n" ^ data p_finish);
  sse 40 false (data "{\"type\":\"response.failed\"}" ^ data p_finish);
  sse 41 false (data "{\"type\":\"response.incomplete\"}" ^ data p_finish);
  sse 42 false
    (data
       "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":5}}"
     ^ data p_delta ^ data p_finish)

let sse_all () =
  sse_a ();
  sse_b ();
  sse_c ();
  sse_d ()

(* --- json_text section --- *)

let jt i j = Printf.printf "jt:%d=%s\n" i (esc (Turn.json_text j))

let jt_floats () =
  jt 0 Message.Null;
  jt 1 (bv true);
  jt 2 (bv false);
  jt 3 (iv 0);
  jt 4 (iv (-5));
  jt 5 (iv 4611686018427387903);
  jt 6 (fv "0");
  jt 7 (fbits nzero_bits);
  jt 8 (fv "1.5");
  jt 9 (fv "100000");
  jt 10 (fv "1000000");
  jt 11 (fv "0.0001");
  jt 12 (fv "0.00001");
  jt 13 (fv "1234567");
  jt 14 (fv "1e20");
  jt 15 (fbits minsub_bits);
  jt 16 (fbits inf_bits);
  jt 17 (fbits ninf_bits);
  jt 18 (fbits nan_bits);
  jt 19 (fv "1234565");
  jt 20 (fv "999999.5");
  jt 21 (fv "0.1");
  jt 22 (fv "0.333333333333333333333");
  jt 23 (fv "2.5e-5");
  jt 24 (fv "123.456");
  jt 25 (fv "1e15");
  jt 26 (fv "123456789");
  jt 27 (fv "-2.5");
  jt 28 (fv "6.02e23");
  jt 29 (fv "999999");
  jt 30 (fv "9999999");
  jt 31 (fv "0.000123456");
  jt 32 (fv "1.000001");
  jt 33 (fv "5e-324");
  jt 34 (fv "2.2250738585072014e-308");
  jt 35 (fv "1.7976931348623157e308");
  jt 36 (fv "100");
  jt 37 (fv "0.5");
  jt 38 (fv "123456789012345678")

let jt_strings () =
  jt 40 (sv "a\"b");
  jt 41 (sv "a\\b");
  jt 42 (sv "a\nb");
  jt 43 (sv "a\rb");
  jt 44 (sv "a\tb");
  jt 45 (sv "a\bb");
  jt 46 (sv "a\012b");
  jt 47 (sv "a\x01b");
  jt 48 (sv "a\x1fb");
  jt 49 (sv "a\x7fb");
  jt 50 (sv "h\xc3\xa9llo");
  jt 51 (sv "");
  jt 52 (sv "/slash/");
  jt 53 (sv "\x00")

let jt_structs () =
  jt 60 (obj []);
  jt 61 (arr []);
  jt 62 (obj [ ("a", iv 1); ("a", iv 2) ]);
  jt 63 (obj [ ("a", arr [ iv 1; fv "2.5"; sv "x" ]) ]);
  jt 64 (arr [ obj [ ("k", Message.Null) ]; bv true ]);
  jt 65 (obj [ ("a\"b", iv 1) ]);
  jt 66 (obj [ ("deep", obj [ ("deeper", arr [ obj [] ]) ]) ]);
  jt 67 (arr [ fv "0.1"; fbits inf_bits; fbits nan_bits ]);
  jt 68 (obj [ ("n", Message.Null); ("b", bv false); ("s", sv "") ])

let jt_all () =
  jt_floats ();
  jt_strings ();
  jt_structs ()

(* --- tokens section --- *)

let toku nc out rs cr cw : Turn.usage =
  {
    Turn.empty_usage with
    nonCachedInputTokens = nc;
    outputTokens = out;
    reasoningTokens = rs;
    cacheReadInputTokens = cr;
    cacheWriteInputTokens = cw;
  }

let tok i u =
  Printf.printf "tok:%d=%s\n" i (tokens_canon (Turn.tokens_of_usage u))

let tok_all () =
  tok 0 None;
  tok 1 (Some (toku None None None None None));
  tok 2 (Some (toku None (Some (fb "10")) (Some (fb "3")) None None));
  tok 3 (Some (toku None (Some (fb "3")) (Some (fb "10")) None None));
  tok 4 (Some (toku None (Some (Int64.float_of_bits nan_bits)) None None None));
  tok 5
    (Some
       (toku None (Some (Int64.float_of_bits inf_bits))
          (Some (Int64.float_of_bits inf_bits)) None None));
  tok 6 (Some (toku None (Some (Int64.float_of_bits inf_bits)) None None None));
  tok 7 (Some (toku (Some (Int64.float_of_bits nzero_bits)) None None None None));
  tok 8 (Some (toku (Some (fb "-5")) None None None None));
  tok 9 (Some (toku (Some (fb "2.5")) None None None None));
  tok 10 (Some (toku None None None (Some (fb "1e300")) None));
  tok 11 (Some (toku None (Some (fb "0.1")) (Some (fb "0.2")) None None));
  tok 12
    (Some
       (toku None (Some (Int64.float_of_bits minsub_bits)) (Some (fb "0"))
          None None));
  tok 13
    (Some
       (toku (Some (fb "100")) (Some (fb "50")) (Some (fb "20"))
          (Some (fb "10")) (Some (fb "5"))));
  tok 14
    (Some
       (toku None (Some (fb "0")) (Some (Int64.float_of_bits nzero_bits))
          None None));
  tok 15
    (Some
       (toku (Some (Int64.float_of_bits nan_bits))
          (Some (Int64.float_of_bits ninf_bits)) (Some (fb "-1"))
          (Some (Int64.float_of_bits nan_bits))
          (Some (Int64.float_of_bits inf_bits))));
  tok 16 (Some (toku None (Some (fb "5e-324")) (Some (fb "5e-324")) None None));
  tok 17
    (Some (toku None (Some (fb "1e308")) (Some (fb "-1e308")) None None))

(* --- direct fold / parse_all surfaces --- *)

let fold_direct () =
  let events = List.filter_map Turn.decode seq8 in
  (* Turn.fold reduces left-to-right; set the clock per step by
     folding manually with the same stamps the harness injects. *)
  let state =
    List.fold_left
      (fun (st, i) ev ->
        Message.set_now_ms (Int64.of_int (50000 + (i * 7)));
        (Turn.reduce st ev, i + 1))
      (Turn.empty (), 0) events
    |> fst
  in
  Printf.printf "fd:text=%s\n" (esc (Turn.text state));
  print_complete "fd:" (Turn.complete state);
  let empty_state = Turn.fold [] in
  Printf.printf "fd:empty_partial=%s\n"
    (opt_str (Turn.partial_text empty_state));
  print_complete "fd:empty:" (Turn.complete empty_state)

let pa i include_done body =
  Printf.printf "pa:%d=%s\n" i
    (match Stream.parse_all ~include_done body with
     | payloads ->
         "[" ^ String.concat ";" (List.map esc payloads) ^ "]"
     | exception Stream.Framing_error msg -> "framing:" ^ esc msg)

let pa_all () =
  pa 0 false (data p_delta ^ data p_finish);
  pa 1 true (data p_delta ^ data "[DONE]" ^ data p_finish);
  pa 2 false (data p_delta ^ data "[DONE]" ^ data p_finish);
  pa 3 false (data "{\"type\":\"error\"}" ^ data p_delta ^ data p_finish);
  pa 4 false "data: a\ndata: b\n\ndata: c\n\n";
  pa 5 false "event: x\ndata: [DONE]\n\ndata: after\n\n";
  pa 6 true "event: x\ndata: [DONE]\n\ndata: after\n\n";
  pa 7 false
    ("data: {\"type\":\"text-delta\",\"id\":\"a\",\"text\":\"hi\"}\n\n"
     ^ "data: {\"type\":\"finish\",\"reason\":\"stop\"}\n\n"
     ^ "data: extra\n\n")

let () =
  fr_all ();
  bill_all ();
  dec_all ();
  parse_nums ();
  parse_strs ();
  parse_structs ();
  pdec_all ();
  fold_all ();
  fold_direct ();
  pa_all ();
  wr_all ();
  sse_all ();
  jt_all ();
  tok_all ()
