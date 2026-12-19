(* Differential oracle for session_usage: drives the real
   lib/session_usage.ml over the same cases as the SLA harness.
   Message is the verbatim json/tokens type extraction from
   lib/message.ml (lines 64-71 and 169-175), as in slice 1:
   session_usage.ml only uses those two types. *)

let f64_dump x =
  if Float.is_nan x then "nan"
  else Printf.sprintf "%016Lx" (Int64.bits_of_float x)

let tokens_dump (t : Message.tokens) =
  Printf.sprintf "in=%s,out=%s,rs=%s,cr=%s,cw=%s" (f64_dump t.Message.input)
    (f64_dump t.Message.output) (f64_dump t.Message.reasoning)
    (f64_dump t.Message.cache_read) (f64_dump t.Message.cache_write)

let recorded_dump (r : Session_usage.recorded) =
  Printf.sprintf "cost=%s|%s" (f64_dump r.Session_usage.cost)
    (tokens_dump r.Session_usage.tokens)

let opt_str_dump = function
  | Some s -> "Some(" ^ s ^ ")"
  | None -> "None"

let line2 label value = Printf.printf "%s=%s\n" label value

let usage_with ~input ~output ~reasoning ~cr ~cw =
  {
    Session_usage.empty_usage with
    Session_usage.non_cached_input_tokens = input;
    output_tokens = output;
    reasoning_tokens = reasoning;
    cache_read_input_tokens = cr;
    cache_write_input_tokens = cw;
  }

let cost ~tier ~input ~output ~cr ~cw : Session_usage.cost =
  {
    Session_usage.tier_context_size = tier;
    input;
    output;
    cache_read = cr;
    cache_write = cw;
  }

let tokens_of input output reasoning cr cw : Message.tokens =
  {
    Message.input;
    output;
    reasoning;
    cache_read = cr;
    cache_write = cw;
  }

let inf = Float.infinity
let nan = Float.nan

let () =
  line2 "tokens_empty" (tokens_dump (Session_usage.tokens Session_usage.empty_usage));
  line2 "tokens_basic"
    (tokens_dump
       (Session_usage.tokens
          (usage_with ~input:(Some 100.) ~output:(Some 50.) ~reasoning:(Some 20.)
             ~cr:(Some 30.) ~cw:(Some 10.))));
  line2 "tokens_neg"
    (tokens_dump
       (Session_usage.tokens
          (usage_with ~input:(Some (-5.)) ~output:(Some 10.) ~reasoning:(Some 30.)
             ~cr:(Some (-1.)) ~cw:None)));
  line2 "tokens_inf"
    (tokens_dump
       (Session_usage.tokens
          (usage_with ~input:(Some inf) ~output:(Some inf) ~reasoning:(Some inf)
             ~cr:(Some (-.inf)) ~cw:(Some nan))));
  line2 "visible_basic"
    (f64_dump
       (Session_usage.visible_output_tokens
          (usage_with ~input:None ~output:(Some 50.) ~reasoning:(Some 20.) ~cr:None
             ~cw:None)));
  line2 "visible_neg"
    (f64_dump
       (Session_usage.visible_output_tokens
          (usage_with ~input:None ~output:(Some 10.) ~reasoning:(Some 30.) ~cr:None
             ~cw:None)));
  line2 "visible_inf_inf"
    (f64_dump
       (Session_usage.visible_output_tokens
          (usage_with ~input:None ~output:(Some inf) ~reasoning:(Some inf) ~cr:None
             ~cw:None)));
  line2 "visible_nan"
    (f64_dump
       (Session_usage.visible_output_tokens
          (usage_with ~input:None ~output:(Some nan) ~reasoning:None ~cr:None ~cw:None)));
  line2 "visible_none"
    (f64_dump (Session_usage.visible_output_tokens Session_usage.empty_usage));
  let usage_native raw =
    { Session_usage.empty_usage with Session_usage.native = [ ("anthropic", raw) ] }
  in
  let ttl_case label raw =
    line2 label (opt_str_dump (Session_usage.cache_ttl (usage_native raw) "anthropic"))
  in
  line2 "ttl_missing_key"
    (opt_str_dump (Session_usage.cache_ttl Session_usage.empty_usage "anthropic"));
  ttl_case "ttl_1h"
    (Message.Object
       [ ("cache_creation", Message.Object [ ("ephemeral_1h_input_tokens", Message.Int 5) ]) ]);
  ttl_case "ttl_5m"
    (Message.Object
       [
         ( "cache_creation",
           Message.Object [ ("ephemeral_5m_input_tokens", Message.Float 2.5) ] );
       ]);
  ttl_case "ttl_1h_wins"
    (Message.Object
       [
         ( "cache_creation",
           Message.Object
             [
               ("ephemeral_5m_input_tokens", Message.Int 5);
               ("ephemeral_1h_input_tokens", Message.Int 1);
             ] );
       ]);
  ttl_case "ttl_zero"
    (Message.Object
       [ ("cache_creation", Message.Object [ ("ephemeral_1h_input_tokens", Message.Int 0) ]) ]);
  ttl_case "ttl_neg"
    (Message.Object
       [
         ( "cache_creation",
           Message.Object [ ("ephemeral_1h_input_tokens", Message.Float (-3.)) ] );
       ]);
  ttl_case "ttl_creation_nonobj"
    (Message.Object [ ("cache_creation", Message.Int 7) ]);
  ttl_case "ttl_details_30m"
    (Message.Object
       [
         ( "input_tokens_details",
           Message.Object
             [ ("cache_write_tokens_details", Message.Object [ ("ttl_30m_tokens", Message.Int 1) ]) ]
         );
       ]);
  ttl_case "ttl_details_12h"
    (Message.Object
       [
         ( "prompt_tokens_details",
           Message.Object
             [ ("cache_write_tokens_details", Message.Object [ ("ttl_12h_tokens", Message.Int 1) ]) ]
         );
       ]);
  ttl_case "ttl_details_both"
    (Message.Object
       [
         ( "input_tokens_details",
           Message.Object
             [
               ( "cache_write_tokens_details",
                 Message.Object
                   [ ("ttl_12h_tokens", Message.Int 9); ("ttl_30m_tokens", Message.Int 9) ] );
             ] );
       ]);
  ttl_case "ttl_details_nonobj"
    (Message.Object [ ("input_tokens_details", Message.String "x") ]);
  ttl_case "ttl_raw_nonobj" (Message.Int 3);
  ttl_case "ttl_string_val"
    (Message.Object
       [
         ( "cache_creation",
           Message.Object [ ("ephemeral_1h_input_tokens", Message.String "5") ] );
       ]);
  let t = tokens_of 1000000. 500000. 100000. 200000. 50000. in
  line2 "cost_none" (f64_dump (Session_usage.calculate_cost [] t None));
  line2 "cost_default"
    (f64_dump
       (Session_usage.calculate_cost
          [ cost ~tier:None ~input:3. ~output:15. ~cr:0.3 ~cw:3.75 ]
          t None));
  line2 "cost_tier_miss"
    (f64_dump
       (Session_usage.calculate_cost
          [
            cost ~tier:None ~input:3. ~output:15. ~cr:0.3 ~cw:3.75;
            cost ~tier:(Some 2000000.) ~input:6. ~output:30. ~cr:0.6 ~cw:7.5;
          ]
          t None));
  line2 "cost_tier_hit"
    (f64_dump
       (Session_usage.calculate_cost
          [
            cost ~tier:None ~input:3. ~output:15. ~cr:0.3 ~cw:3.75;
            cost ~tier:(Some 1000000.) ~input:6. ~output:30. ~cr:0.6 ~cw:7.5;
          ]
          t None));
  line2 "cost_tier_boundary"
    (f64_dump
       (Session_usage.calculate_cost
          [
            cost ~tier:None ~input:3. ~output:15. ~cr:0.3 ~cw:3.75;
            cost ~tier:(Some 1250000.) ~input:6. ~output:30. ~cr:0.6 ~cw:7.5;
          ]
          t None));
  line2 "cost_two_tiers"
    (f64_dump
       (Session_usage.calculate_cost
          [
            cost ~tier:None ~input:1. ~output:1. ~cr:1. ~cw:1.;
            cost ~tier:(Some 500000.) ~input:2. ~output:2. ~cr:2. ~cw:2.;
            cost ~tier:(Some 1000000.) ~input:4. ~output:4. ~cr:4. ~cw:4.;
          ]
          t None));
  line2 "cost_tier_nan"
    (f64_dump
       (Session_usage.calculate_cost
          [
            cost ~tier:(Some 500000.) ~input:2. ~output:2. ~cr:2. ~cw:2.;
            cost ~tier:(Some Float.nan) ~input:8. ~output:8. ~cr:8. ~cw:8.;
            cost ~tier:None ~input:1. ~output:1. ~cr:1. ~cw:1.;
          ]
          t None));
  line2 "cost_tier_tie"
    (f64_dump
       (Session_usage.calculate_cost
          [
            cost ~tier:(Some 500000.) ~input:2. ~output:2. ~cr:2. ~cw:2.;
            cost ~tier:(Some 500000.) ~input:8. ~output:8. ~cr:8. ~cw:8.;
            cost ~tier:None ~input:1. ~output:1. ~cr:1. ~cw:1.;
          ]
          t None));
  line2 "cost_no_default"
    (f64_dump
       (Session_usage.calculate_cost
          [ cost ~tier:(Some 999999999.) ~input:6. ~output:30. ~cr:0.6 ~cw:7.5 ]
          t None));
  line2 "cost_ctx_some"
    (f64_dump
       (Session_usage.calculate_cost
          [
            cost ~tier:None ~input:3. ~output:15. ~cr:0.3 ~cw:3.75;
            cost ~tier:(Some 1000000.) ~input:6. ~output:30. ~cr:0.6 ~cw:7.5;
          ]
          t (Some 10.)));
  line2 "cost_ctx_neg"
    (f64_dump
       (Session_usage.calculate_cost
          [ cost ~tier:None ~input:3. ~output:15. ~cr:0.3 ~cw:3.75 ]
          t (Some (-5.))));
  line2 "cost_inf_price"
    (f64_dump
       (Session_usage.calculate_cost
          [ cost ~tier:None ~input:inf ~output:nan ~cr:0.3 ~cw:3.75 ]
          t None));
  let billed = tokens_of 10. 7. 3. 5. 5. in
  line2 "sized_none" (tokens_dump (Session_usage.context_sized_tokens billed None));
  line2 "sized_equal"
    (tokens_dump (Session_usage.context_sized_tokens billed (Some 20.)));
  line2 "sized_greater"
    (tokens_dump (Session_usage.context_sized_tokens billed (Some 35.)));
  line2 "sized_half"
    (tokens_dump (Session_usage.context_sized_tokens billed (Some 10.)));
  line2 "sized_zero"
    (tokens_dump (Session_usage.context_sized_tokens billed (Some 0.)));
  line2 "sized_neg"
    (tokens_dump (Session_usage.context_sized_tokens billed (Some (-10.))));
  line2 "sized_prompt0"
    (tokens_dump
       (Session_usage.context_sized_tokens (tokens_of 0. 7. 3. 0. 0.) (Some 5.)));
  line2 "sized_round"
    (tokens_dump
       (Session_usage.context_sized_tokens (tokens_of 3. 0. 0. 3. 3.) (Some 6.)));
  line2 "round_half_up_25" (f64_dump (Session_usage.round_half_up 2.5));
  line2 "round_half_up_neg" (f64_dump (Session_usage.round_half_up (-2.5)));
  line2 "round_half_up_big" (f64_dump (Session_usage.round_half_up 4503599627370496.));
  let costs = [ cost ~tier:None ~input:3. ~output:15. ~cr:0.3 ~cw:3.75 ] in
  let u = usage_with ~input:(Some 100.) ~output:(Some 50.) ~reasoning:(Some 20.) ~cr:(Some 30.) ~cw:(Some 10.) in
  line2 "record_estimate" (recorded_dump (Session_usage.record u costs));
  let u2 =
    {
      u with
      Session_usage.cost_source = Some "provider";
      cost_usd = Some 0.;
    }
  in
  line2 "record_provider_zero" (recorded_dump (Session_usage.record u2 costs));
  let u3 =
    {
      u with
      Session_usage.cost_source = Some "provider";
      cost_usd = Some (-2.5);
      context_tokens = Some 70.;
    }
  in
  line2 "record_provider_neg_ctx" (recorded_dump (Session_usage.record u3 costs));
  let u4 = { u with Session_usage.cost_source = Some "provider" } in
  line2 "record_provider_nousd" (recorded_dump (Session_usage.record u4 costs));
  let u5 =
    {
      u with
      Session_usage.cost_source = Some "estimate";
      cost_usd = Some 99.;
      context_tokens = Some 1000.;
    }
  in
  line2 "record_estimate_ctx" (recorded_dump (Session_usage.record u5 costs));
  let r1 = Session_usage.record u costs in
  let r2 = Session_usage.record u2 costs in
  line2 "add_basic" (recorded_dump (Session_usage.add r1 r2));
  let rinf : Session_usage.recorded =
    { Session_usage.tokens = tokens_of inf 0. 0. 0. 0.; cost = inf }
  in
  line2 "add_inf" (recorded_dump (Session_usage.add r1 rinf))
