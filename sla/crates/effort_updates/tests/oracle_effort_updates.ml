(* Differential oracle for effort_updates: runs the real
   lib/effort_updates.ml (oracle_src copy) over the case list
   mirrored in effort_updates_harness.sla and prints one escaped
   line per observation. Case surface: test/test_ut_ai10.ml
   (the effort-updates.test.ts port) plus probes over every
   public function. *)

module E = Effort_updates

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" code)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let bool_s b = if b then "1" else "0"
let opt_s = function None -> "-" | Some s -> esc s

let rec show_json = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i" ^ string_of_int i
  | Message.Float f -> Printf.sprintf "f%016Lx" (Int64.bits_of_float f)
  | Message.String s -> "s:" ^ esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map show_json items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ show_json v) fields)
      ^ "}"

let opt_json = function None -> "-" | Some j -> show_json j

let enc_msg = function
  | E.User t -> "U(" ^ esc t ^ ")"
  | E.Assistant t -> "A(" ^ esc t ^ ")"
  | E.Assistant_tool_call { id; name } -> "TC(" ^ esc id ^ "," ^ esc name ^ ")"
  | E.Tool_result { id; name; result } ->
      "TR(" ^ esc id ^ "," ^ esc name ^ "," ^ show_json result ^ ")"
  | E.System t -> "S(" ^ esc t ^ ")"
  | E.Effort { effort; previous } ->
      "E(" ^ opt_s effort ^ "|" ^ opt_s previous ^ ")"

let enc_msgs msgs = "[" ^ String.concat " ~ " (List.map enc_msg msgs) ^ "]"

let u t = E.User t
let a t = E.Assistant t
let tc id name = E.Assistant_tool_call { id; name }
let tr id name result = E.Tool_result { id; name; result }
let sys t = E.System t
let eff e p = E.Effort { effort = e; previous = p }
let some s = Some s

let obj = E.obj
let str = E.str
let arr items = Message.Array items

let mk ?(protocol = E.Anthropic_messages) id msgs =
  E.make_request ~model_id:id ~protocol msgs

let conv = [ u "Before."; eff (some "low") (some "high"); u "After." ]

let proto_name = function
  | E.Anthropic_messages -> "anthropic"
  | E.Mantle_messages -> "mantle"
  | E.Wrapped_messages -> "wrapped"
  | E.Openai_responses -> "openai"
  | E.Open_responses -> "open"
  | E.Other -> "other"

let ov_name = function None -> "n" | Some true -> "t" | Some false -> "f"

let anthropic_ids =
  [
    "claude-opus-5";
    "claude-opus-5-20260901";
    "anthropic/claude-opus-5";
    "claude-fable-5-1";
    "claude-mythos-5-1";
    "claude-opus-5-5";
    "claude-sonnet-5-5";
    "anthropic/claude-sonnet-5-5";
    "claude-sonnet-6";
    "claude-haiku-6";
    "claude-fable-5";
    "claude-opus-4-8";
    "claude-sonnet-5";
    "claude-sonnet-5-20260801";
    "kimi-k2.5";
    "claude-opus-4-7";
    "claude-opus-4-8-20260101";
    "us.anthropic.claude-sonnet-4-5-20250929-v1:0";
    "anthropic.claude-opus-5";
    "claude-opus-10-2";
    "CLAUDE-OPUS-5-5";
    "claude-haiku-4-5";
    "claude-opus-5.1";
    "claude-opus-5.12";
    "claude-opus-5.123";
    "claude-opus-5-123";
    "claude-opus-5x";
    "xclaude-opus-5";
    "x.claude-opus-5";
    "claude-opus-5@vertex";
    "claude-opus-5:foo";
    "claude-opus-";
    "claude--5";
    "claude-5";
    "test-model";
    "";
    "claude-opus-05";
    "claude-opus-5-01";
    "claude-opus-5-";
    "claude-opus-5.";
    "claude-opus-5.x";
    "claude-opus-5.1x";
    "claude-opus-5-1x";
    "a/claude-opus-5/b";
    "claude-opus-5-5-20260101";
  ]

let responses_ids =
  [
    "gpt-6-astra";
    "openai/gpt-6-astra";
    "gpt-6-sol";
    "gpt-6-luna";
    "gpt-6";
    "gpt-6.1-sol";
    "GPT-6.1-SOL";
    "gpt-6-astra-2026-09-01";
    "gpt-6-sol-pro";
    "gpt-7";
    "openai/gpt-7.2-new-family";
    "gpt-10.1";
    "gpt-5";
    "gpt-5.6-sol";
    "gpt-5.10";
    "not-gpt-6-sol";
    "gpt-6foo";
    "gpt-6.x-sol";
    "future-model";
    "gpt-6.";
    "gpt-6.1.2";
    "gpt-06";
    "gpt-6-";
    "/gpt-6";
    "a/gpt-6";
    "agpt-6";
    "gpt-";
    "gpt-100";
    "gpt-6.10";
    "gpt-5.6";
    "x/gpt-5/y/gpt-7";
    "gpt-5/gpt-7";
  ]

let section_claude_version () =
  List.iter
    (fun id ->
      let v =
        match E.claude_version id with
        | None -> "-"
        | Some (family, major, minor) ->
            Printf.sprintf "%s,%d,%d" (esc family) major minor
      in
      Printf.printf "cv %s = %s\n" (esc id) v)
    anthropic_ids

let section_supports_anthropic () =
  let overrides = [ None; Some true; Some false ] in
  let thinkings = [ None; Some "disabled"; Some "between_tools"; Some "enabled"; Some "adaptive" ] in
  List.iter
    (fun id ->
      List.iter
        (fun ov ->
          List.iter
            (fun th ->
              let r =
                {
                  (mk id conv) with
                  E.updates_override = ov;
                  thinking = th;
                }
              in
              Printf.printf "sa %s ov=%s th=%s sup=%s anth=%s mantle=%s native=%s\n"
                (esc id) (ov_name ov) (opt_s th) (bool_s (E.supports r))
                (bool_s (E.supports_anthropic r))
                (bool_s (E.supports_mantle r))
                (bool_s (E.supports_native_system_updates r)))
            thinkings)
        overrides)
    anthropic_ids

let section_supports_responses () =
  let overrides = [ None; Some true; Some false ] in
  List.iter
    (fun id ->
      List.iter
        (fun ov ->
          let r =
            {
              (mk ~protocol:E.Openai_responses id conv) with
              E.updates_override = ov;
            }
          in
          Printf.printf "sr %s ov=%s sup=%s oai=%s\n" (esc id) (ov_name ov)
            (bool_s (E.supports r))
            (bool_s (E.supports_openai_responses r)))
        overrides)
    responses_ids;
  (* blocker cross with override None *)
  let cms = [ None; Some (arr [ obj [ ("type", str "compaction") ] ]) ] in
  let persistents = [ false; true ] in
  let rmodes = [ None; Some "pro"; Some "auto" ] in
  let brmodes = [ None; Some "pro" ] in
  List.iter
    (fun id ->
      List.iter
        (fun cm ->
          List.iter
            (fun persistent ->
              List.iter
                (fun rmode ->
                  List.iter
                    (fun brmode ->
                      let r =
                        {
                          (mk ~protocol:E.Openai_responses id conv) with
                          E.context_management = cm;
                          persistent_reasoning = persistent;
                          reasoning_mode = rmode;
                          body_reasoning_mode = brmode;
                        }
                      in
                      Printf.printf
                        "srb %s cm=%s per=%s rm=%s brm=%s sup=%s\n" (esc id)
                        (bool_s (cm <> None)) (bool_s persistent)
                        (opt_s rmode) (opt_s brmode) (bool_s (E.supports r)))
                    brmodes)
                rmodes)
            persistents)
        cms)
    [ "gpt-6-astra"; "gpt-5"; "gpt-7" ]

let section_supports_wrapped () =
  let protocols = [ E.Wrapped_messages; E.Open_responses; E.Other; E.Mantle_messages ] in
  let overrides = [ None; Some true; Some false ] in
  List.iter
    (fun protocol ->
      List.iter
        (fun ov ->
          List.iter
            (fun id ->
              let r =
                {
                  (mk ~protocol id conv) with
                  E.updates_override = ov;
                }
              in
              Printf.printf "sw %s %s ov=%s sup=%s\n" (proto_name protocol)
                (esc id) (ov_name ov) (bool_s (E.supports r)))
            [ "claude-opus-5"; "claude-opus-5-5"; "gpt-6"; "test-model" ])
        overrides)
    protocols

let msg_cases =
  [
    ("empty", []);
    ("plain", [ u "a"; a "b" ]);
    ("conv", conv);
    ("markers", [ eff (some "low") None; eff None (some "low") ]);
    ( "toolhold",
      [
        u "q";
        tc "c1" "lookup";
        eff (some "low") (some "high");
        tr "c1" "lookup" (obj [ ("temp", Message.Int 72) ]);
        u "next";
      ] );
    ( "syshold",
      [ tc "c1" "n"; sys "s1"; tr "c1" "n" (str "ok"); sys "after" ] );
    ( "twopending",
      [
        tc "c1" "n";
        tc "c2" "n";
        sys "s";
        tr "c2" "n" (str "r2");
        eff (some "low") None;
        tr "c1" "n" (str "r1");
        u "end";
      ] );
    ("unknownresult", [ tr "cx" "n" (str "r"); sys "s" ]);
    ( "dupcalls",
      [ tc "c1" "n"; tc "c1" "n"; sys "s"; tr "c1" "n" (str "r"); u "x" ] );
    ("resultfirst", [ tr "c1" "n" (str "r"); tc "c1" "n"; sys "s" ]);
    ( "nested",
      [
        u "a";
        tc "c1" "n";
        a "mid";
        sys "s";
        tr "c1" "n" (str "r");
        eff (some "high") (some "low");
        tc "c2" "n";
        tr "c2" "n" (str "r2");
      ] );
    ( "heldend",
      [ tc "c1" "n"; sys "s1"; eff (some "low") None; sys "s2" ] );
    ( "effvariants",
      [ eff None None; u "x"; eff (some "low") None ] );
    ( "driftmulti",
      [ eff (some "low") (some "high"); u "x"; eff (some "med") (some "low") ]
    );
    ( "sysmix",
      [ tc "c1" "n"; eff (some "low") None; sys "s"; tr "c1" "n" (str "r") ]
    );
  ]

let section_messages () =
  List.iter
    (fun (name, msgs) ->
      Printf.printf "case %s in=%s\n" name (enc_msgs msgs);
      let base = mk "claude-opus-5" msgs in
      Printf.printf " strip=%s\n"
        (enc_msgs (E.strip_effort_updates base).E.messages);
      Printf.printf " applyA=%s\n"
        (enc_msgs (E.apply_effort_updates base).E.messages);
      let other = mk ~protocol:E.Other "gemini-3.5-flash" msgs in
      Printf.printf " applyO=%s\n"
        (enc_msgs (E.apply_effort_updates other).E.messages);
      Printf.printf " norm=%s\n" (enc_msgs (E.normalize_tool_history msgs));
      List.iter
        (fun cur ->
          let resolved, frozen = E.resolve_effort_updates base cur in
          Printf.printf " resolve cur=%s frozen=%s msgs=%s\n" (opt_s cur)
            (opt_s frozen) (enc_msgs resolved.E.messages))
        [ None; Some "low"; Some "high"; Some "med" ])
    msg_cases

let print_anthropic name request =
  let messages, output_config = E.compile_anthropic request in
  Printf.printf "anth %s msgs=%s oc=%s\n" name (show_json messages)
    (opt_json output_config);
  Printf.printf "anthj %s %s\n" name (esc (E.json_to_string messages))

let section_anthropic () =
  let opus5 = mk "claude-opus-5" [] in
  let withm r msgs = { r with E.messages = msgs } in
  print_anthropic "a1" { (withm opus5 conv) with E.native_effort = Some "low" };
  print_anthropic "a2" (withm opus5 conv);
  let format =
    obj [ ("type", str "json_schema"); ("schema", obj [ ("type", str "object") ]) ]
  in
  print_anthropic "a3"
    {
      (withm opus5
         [
           u "One.";
           eff (some "low") None;
           u "Two.";
           eff None (some "low");
           u "Three.";
         ])
      with
      E.format = Some format;
    };
  print_anthropic "a4"
    { (withm (mk "claude-sonnet-5" []) conv) with E.native_effort = Some "low" };
  print_anthropic "a5"
    {
      (withm opus5
         [ u "first"; a "reply"; u "latest"; eff (some "low") (some "high") ])
      with
      E.native_effort = Some "low";
      cache_auto = true;
    };
  print_anthropic "a6" { (withm opus5 [ u "a"; a "b" ]) with E.cache_auto = true };
  print_anthropic "a7"
    {
      (withm opus5 [ eff (some "low") (some "high") ])
      with
      E.native_effort = Some "low";
      cache_auto = true;
    };
  print_anthropic "a8"
    {
      (withm opus5 [ u "a"; tc "c1" "n"; tr "c1" "n" (str "r") ])
      with
      E.cache_auto = true;
    };
  print_anthropic "a9"
    { (withm opus5 conv) with E.native_effort = Some "low" };
  print_anthropic "a10"
    {
      (withm opus5
         [
           u "Weather?";
           tc "call_1" "lookup";
           eff (some "low") (some "high");
           tr "call_1" "lookup" (obj [ ("temp", Message.Int 72) ]);
         ])
      with
      E.native_effort = Some "low";
    };
  print_anthropic "a11"
    {
      (withm opus5
         [
           u "Fix it.";
           a "Done.";
           eff (some "low") (some "high");
           sys "Update.";
           u "Next.";
         ])
      with
      E.native_effort = Some "low";
    };
  let opus47 = mk "claude-opus-4-7" [] in
  print_anthropic "a12" (withm opus47 [ sys "s"; u "a" ]);
  print_anthropic "a13" (withm opus47 [ u "a"; a "b"; sys "s" ]);
  print_anthropic "a14" (withm opus47 [ u "a"; sys "s" ]);
  print_anthropic "a15" (withm opus47 [ u "a"; sys "s1"; sys "s2"; a "b" ]);
  print_anthropic "a16"
    {
      (withm opus5 [ u "a"; eff (some "low") (some "high"); sys "s"; u "b" ])
      with
      E.native_effort = Some "low";
    };
  print_anthropic "a17"
    {
      (withm opus5 [ u "a"; sys "s"; eff (some "low") (some "high") ])
      with
      E.native_effort = Some "low";
    };
  print_anthropic "a18" (withm opus5 [ sys "s" ]);
  print_anthropic "a19" (withm opus5 [ sys "s"; a "b" ]);
  print_anthropic "a20"
    (withm opus5
       [
         tc "c1" "n";
         tc "c2" "n";
         tr "c1" "n" (str "r1");
         tr "c2" "n" (obj [ ("x", Message.Int 1) ]);
       ]);
  print_anthropic "a21" (withm opus5 [ u "a"; tr "c1" "n" (str "r") ]);
  print_anthropic "a22a"
    (withm opus5 [ tc "c1" "n"; tr "c1" "n" (Message.Float 1.5) ]);
  print_anthropic "a22b"
    (withm opus5 [ tc "c1" "n"; tr "c1" "n" (Message.Bool true) ]);
  print_anthropic "a22c" (withm opus5 [ tc "c1" "n"; tr "c1" "n" Message.Null ]);
  print_anthropic "a22d"
    (withm opus5
       [ tc "c1" "n"; tr "c1" "n" (arr [ Message.Int 1; str "a\"b\nc" ]) ]);
  print_anthropic "a22e"
    (withm opus5
       [
         tc "c1" "n";
         tr "c1" "n"
           (obj [ ("k\"y", str "v\\x"); ("n", obj [ ("f", Message.Float 0.1) ]) ]);
       ]);
  print_anthropic "a23"
    { (withm opus5 conv) with E.native_effort = Some "medium" };
  print_anthropic "a24" { (withm opus5 [ u "a" ]) with E.format = Some format };
  print_anthropic "a25"
    {
      (withm opus5 conv)
      with
      E.native_effort = Some "low";
      format = Some format;
    };
  print_anthropic "a26"
    {
      (mk ~protocol:E.Mantle_messages "anthropic.claude-opus-5" conv)
      with
      E.native_effort = Some "low";
    };
  print_anthropic "a27"
    {
      (mk ~protocol:E.Mantle_messages "anthropic.claude-opus-5-5" conv)
      with
      E.native_effort = Some "low";
    };
  print_anthropic "a28"
    {
      (mk ~protocol:E.Wrapped_messages "test-model"
         [ u "a"; sys "s"; eff (some "low") (some "high") ])
      with
      E.updates_override = Some true;
      native_effort = Some "low";
    };
  print_anthropic "a29"
    {
      (withm (mk "claude-sonnet-5-5" []) conv)
      with
      E.native_effort = Some "low";
      thinking = Some "disabled";
    };
  print_anthropic "a30a"
    {
      (withm opus5 conv)
      with
      E.updates_override = Some false;
      native_effort = Some "low";
    };
  print_anthropic "a30b"
    {
      (withm (mk "claude-sonnet-5" []) conv)
      with
      E.updates_override = Some true;
      native_effort = Some "low";
    };
  print_anthropic "a31" { opus5 with E.native_effort = Some "low" };
  print_anthropic "a32"
    {
      (withm opus5 [ eff (some "low") (some "high") ])
      with
      E.native_effort = Some "low";
    };
  print_anthropic "a33"
    (withm opus5 [ u "a"; sys "s"; tc "c1" "n"; tr "c1" "n" (str "r") ]);
  print_anthropic "a34"
    {
      (withm opus5 [ u "a"; sys "s"; u "b"; eff (some "low") (some "high") ])
      with
      E.native_effort = Some "low";
      cache_auto = true;
    };
  print_anthropic "a35" (withm (mk "claude-opus-4-8" []) [ u "a"; sys "s"; a "b" ]);
  print_anthropic "a36" (withm (mk "claude-fable-5" []) [ sys "s"; u "a" ]);
  print_anthropic "a37" (withm opus5 [ a "say \"hi\"\n\\done\t\x01" ]);
  print_anthropic "a38"
    {
      (withm opus5
         [
           tc "c1" "n";
           tr "c1" "n" (str "r1");
           eff (some "low") (some "high");
           tr "c2" "n" (str "r2");
         ])
      with
      E.native_effort = Some "low";
    }

let section_betas () =
  let opus5 = mk "claude-opus-5" [] in
  let marker_msgs, _ =
    E.compile_anthropic
      { opus5 with E.messages = conv; native_effort = Some "low" }
  in
  let plain_msgs, _ =
    E.compile_anthropic
      {
        (mk "claude-sonnet-5" [])
        with
        E.messages = conv;
        native_effort = Some "low";
      }
  in
  let print_betas name msgs existing =
    Printf.printf "beta %s = %s\n" name
      (String.concat "|" (List.map esc (E.anthropic_betas msgs existing)))
  in
  print_betas "b1" marker_msgs (Some "existing-beta");
  print_betas "b2" plain_msgs (Some "existing-beta");
  print_betas "b3" marker_msgs None;
  print_betas "b4" marker_msgs (Some "");
  print_betas "b5" marker_msgs (Some "a, b ,a");
  print_betas "b6" marker_msgs (Some "interleaved-thinking-2025-05-14");
  print_betas "b7" marker_msgs (Some "mid-conversation-output-config-2026-07-01, x");
  print_betas "b8" marker_msgs (Some "  spaced  ,\t tabbed \n");
  print_betas "b9" marker_msgs (Some ",,,");
  print_betas "b10a" Message.Null (Some "x");
  print_betas "b10b" (Message.Int 3) (Some "x");
  print_betas "b10c" (obj [ ("role", str "system") ]) (Some "x");
  print_betas "b11a" (arr [ obj [ ("role", str "system") ] ]) (Some "x");
  print_betas "b11b"
    (arr [ obj [ ("role", str "user"); ("output_config", obj []) ] ])
    (Some "x");
  print_betas "b11c"
    (arr
       [
         obj
           [
             ("role", str "system");
             ("content", arr [ obj [ ("output_config", obj []) ] ]);
           ];
       ])
    (Some "x");
  print_betas "b12" marker_msgs (Some " \012 x \012 ,y");
  print_betas "b13" marker_msgs
    (Some "interleaved-thinking-2025-05-14,interleaved-thinking-2025-05-14")

let print_responses name request =
  let input, reasoning = E.compile_responses request in
  Printf.printf "resp %s in=%s r=%s\n" name (show_json input)
    (opt_json reasoning);
  Printf.printf "respj %s %s\n" name (esc (E.json_to_string input))

let section_responses () =
  let astra = mk ~protocol:E.Openai_responses "gpt-6-astra" [] in
  let withm r msgs = { r with E.messages = msgs } in
  print_responses "r1" { (withm astra conv) with E.native_effort = Some "low" };
  print_responses "r2"
    {
      (withm astra
         [
           u "Before.";
           eff (some "low") (some "medium");
           eff (some "xhigh") (some "low");
           u "After.";
         ])
      with
      E.native_effort = Some "xhigh";
    };
  print_responses "r3"
    {
      (withm astra
         [
           eff (some "low") (some "max");
           eff (some "med") (some "low");
           eff (some "high") (some "med");
         ])
      with
      E.native_effort = Some "high";
    };
  print_responses "r4"
    (withm astra
       [
         u "One.";
         eff (some "low") None;
         u "Two.";
         eff None (some "low");
         u "Three.";
       ]);
  print_responses "r5" { (withm astra conv) with E.native_effort = Some "xhigh" };
  print_responses "r6"
    {
      (withm astra conv)
      with
      E.native_effort = Some "low";
      context_management = Some (arr [ obj [ ("type", str "compaction") ] ]);
    };
  print_responses "r7a"
    {
      (withm (mk ~protocol:E.Openai_responses "gpt-6-sol" []) conv)
      with
      E.native_effort = Some "low";
      body_reasoning_mode = Some "pro";
    };
  print_responses "r7b"
    {
      (withm (mk ~protocol:E.Openai_responses "gpt-6-sol" []) conv)
      with
      E.native_effort = Some "low";
      reasoning_mode = Some "pro";
    };
  print_responses "r8" { (withm astra [ u "a" ]) with E.reasoning_mode = Some "auto" };
  print_responses "r9"
    {
      (withm astra conv)
      with
      E.native_effort = Some "low";
      reasoning_mode = Some "auto";
    };
  print_responses "r10" (withm astra [ sys "be nice"; u "a" ]);
  print_responses "r11"
    (withm astra
       [
         tc "c1" "n";
         tr "c1" "n" (obj [ ("f", Message.Float 2.5); ("s", str "x\ny") ]);
         tr "c2" "n" (str "plain");
       ]);
  print_responses "r12"
    {
      (withm astra [ eff (some "low") None; u "a" ])
      with
      E.native_effort = Some "low";
    };
  print_responses "r13"
    {
      (withm astra [ sys "s"; eff (some "low") (some "high") ])
      with
      E.native_effort = Some "low";
    };
  let compatible ov =
    {
      (mk ~protocol:E.Open_responses "gpt-6.2-sol" conv)
      with
      E.updates_override = ov;
      native_effort = Some "low";
    }
  in
  print_responses "r14a" (compatible (Some true));
  print_responses "r14b" (compatible None);
  print_responses "r14c" (compatible (Some false));
  print_responses "r15"
    {
      (mk ~protocol:E.Open_responses "test-model" conv)
      with
      E.updates_override = Some true;
      native_effort = Some "low";
    };
  print_responses "r16"
    {
      (mk ~protocol:E.Other "gemini-3.5-flash" conv)
      with
      E.native_effort = Some "low";
    };
  print_responses "r17a"
    {
      (mk ~protocol:E.Mantle_messages "anthropic.claude-opus-5" conv)
      with
      E.native_effort = Some "low";
    };
  print_responses "r17b"
    {
      (mk ~protocol:E.Mantle_messages "anthropic.claude-opus-5-5" conv)
      with
      E.native_effort = Some "low";
    };
  print_responses "r18"
    { astra with E.native_effort = Some "low"; reasoning_mode = Some "pro" };
  print_responses "r19"
    {
      (withm astra conv)
      with
      E.native_effort = Some "low";
      persistent_reasoning = true;
    };
  print_responses "r20a"
    {
      (withm (mk ~protocol:E.Openai_responses "gpt-5.5" []) conv)
      with
      E.updates_override = Some true;
      native_effort = Some "low";
    };
  print_responses "r20b"
    { (withm astra conv) with E.updates_override = Some false; native_effort = Some "low" };
  (* compaction *)
  let print_compact name request =
    let input, reasoning = E.compact_trigger_input request in
    Printf.printf "trig %s in=%s r=%s\n" name (show_json input)
      (opt_json reasoning);
    let input, reasoning = E.compact_endpoint_input request in
    Printf.printf "endp %s in=%s r=%s\n" name (show_json input)
      (opt_json reasoning)
  in
  print_compact "c1" { (withm astra conv) with E.native_effort = Some "low" };
  print_compact "c2"
    {
      (withm astra
         [
           eff (some "low") (some "max");
           eff (some "high") (some "low");
         ])
      with
      E.native_effort = Some "high";
    };
  print_compact "c3"
    {
      (withm astra conv)
      with
      E.native_effort = Some "low";
      context_management = Some (arr []);
    }

let float_bits =
  [
    0x3ff8000000000000L;
    0x3fb999999999999aL;
    0x4415af1d78b58c40L;
    0x3ee4f8b588e368f1L;
    0x40f86a0000000000L;
    0x412e848000000000L;
    0x400921fb54442d11L;
    0x430c6bf526340000L;
    0x4132d68700000000L;
    0x3f202e7ef70994ddL;
    0x3df12e0be826d695L;
    0x412e847f00000000L;
    0x416312cff0000000L;
    0x3f1a36e2eb1c432dL;
    0x419d6f3454000000L;
    0x3e7ad7f29abcaf48L;
    0x405edd2f1a9fbe77L;
    0x444b1ae4d6e2ef50L;
    0x0000000000000001L;
    0x7fefffffffffffffL;
    0x3fe0000000000000L;
    0x4000000000000000L;
    0x4059000000000000L;
    0x416312d000000000L;
    0x3f50624cc010eb79L;
    0x412e847ecccccccdL;
    0x412e847f33333333L;
    0x40fe240b33333333L;
    0x4132d687cccccccdL;
    0x3f1a36e2bf21436aL;
    0x3f1a36e4a2ea40caL;
    0x7ff0000000000000L;
    0xfff0000000000000L;
    0x7ff8000000000000L;
    0xfff8000000000000L;
    0x8000000000000000L;
    0x0000000000000000L;
    0xbff8000000000000L;
    0x7ff0000000000001L;
  ]

let section_json () =
  let all_bytes = String.init 256 Char.chr in
  let values =
    [
      Message.Null;
      Message.Bool true;
      Message.Bool false;
      Message.Int 0;
      Message.Int (-1);
      Message.Int 4611686018427387903;
      Message.Int (-4611686018427387904);
      Message.Int 42;
      str "";
      str "plain";
      str "quote\"back\\slash";
      str "nl\n cr\r tab\t bs\b";
      str all_bytes;
      str "del\x7f";
      str "caf\xc3\xa9";
      str "\x01\x1f\x0b\x0c";
      arr [];
      arr [ Message.Int 1; str "a"; Message.Bool true; Message.Null ];
      arr [ arr [ arr [] ] ];
      obj [];
      obj [ ("a", Message.Int 1); ("b", arr [ Message.Bool true ]) ];
      obj [ ("a", Message.Int 1); ("a", Message.Int 2) ];
      obj [ ("k\"y", str "v\n") ];
      obj [ ("deep", obj [ ("x", arr [ obj [ ("y", str "z") ] ]) ]) ];
    ]
    @ List.map (fun b -> Message.Float (Int64.float_of_bits b)) float_bits
  in
  List.iteri
    (fun i v ->
      Printf.printf "jsj %d = %s\n" i (show_json v);
      Printf.printf "jts %d = %s\n" i (esc (E.json_to_string v)))
    values

let section_wrapped () =
  Printf.printf "wrap = %s\n"
    (String.concat ","
       (List.map (fun (p, a) -> esc p ^ "/" ^ esc a) E.wrapped_apis));
  List.iter
    (fun api ->
      Printf.printf "wproto %s = %s\n" (esc api)
        (proto_name (E.wrapped_protocol api)))
    [ "messages"; "responses"; ""; "Messages"; "x"; "message" ];
  Printf.printf "defaults = %s %s\n" E.anthropic_default_effort
    E.responses_default_effort

let () =
  section_claude_version ();
  section_supports_anthropic ();
  section_supports_responses ();
  section_supports_wrapped ();
  section_messages ();
  section_anthropic ();
  section_betas ();
  section_responses ();
  section_json ();
  section_wrapped ()
