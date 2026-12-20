(* Differential oracle for ai_speech: runs the real
   lib/ai_speech.ml (+ lib/json.ml) over a fixed input
   set covering audio description, unsupported
   pre-flight checks, speed validation, usage-header
   parsing, stream-failure classification and ElevenLabs
   timestamp records. Canonical lines mirror
   ai_speech_harness.sla: strings via Printf %S, floats
   as %016Lx bit patterns, long payloads as length +
   FNV-1a hash + quoted 24-byte head. *)

module A = Ai_speech

let line tag payload = Printf.printf "%s %s\n%!" tag payload
let q s = Printf.sprintf "%S" s
let b2s b = if b then "true" else "false"
let hex64 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let fnv s =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c))) 0x100000001b3L)
    s;
  !h

let payload s =
  Printf.sprintf "len=%d hash=%016Lx head=%S" (String.length s) (fnv s)
    (String.sub s 0 (min 24 (String.length s)))

let opt_i = function None -> "none" | Some n -> string_of_int n
let opt_s = function None -> "none" | Some s -> q s

let desc_s (d : A.described) =
  "mt=" ^ q d.media_type
  ^
  match d.info with
  | None -> " info=none"
  | Some i ->
      Printf.sprintf " fmt=%S enc=%s rate=%s ch=%s" i.format (opt_s i.encoding)
        (opt_i i.sample_rate) (opt_i i.channels)

let unsup_s = function
  | None -> "none"
  | Some (u : A.unsupported) ->
      Printf.sprintf "op=%S prov=%S route=%S" u.operation u.provider u.route

let err_s = function
  | None -> "none"
  | Some A.Provider_incomplete -> "provider_incomplete"
  | Some (A.Invalid_output s) -> "invalid_output " ^ payload s
  | Some (A.Invalid_request s) -> "invalid_request " ^ payload s
  | Some (A.Content_filter s) -> "content_filter " ^ payload s

let pm tag format = line tag (q (A.mime_of_format format))

let pd_o tag format native_format =
  line tag (desc_s (A.describe_openai ~format ~native_format))

let pd_d tag encoding container sample_rate =
  line tag (desc_s (A.describe_deepgram ~encoding ~container ~sample_rate))

let ps tag mime = line tag (opt_i (A.sample_rate_of_mime mime))

let pd_g tag mime_type = line tag (desc_s (A.describe_google ~mime_type))

let pp tag route = line tag (q (A.provider_of_route route))

let pg tag model = line tag (b2s (A.is_gemini_38_tts model))
let pga tag model = line tag (b2s (A.is_gemini_38 model))

let () =
  pm "m01" "wav";
  pm "m02" "pcm";
  pm "m03" "opus";
  pm "m04" "aac";
  pm "m05" "flac";
  pm "m06" "mp3";
  pm "m07" "";
  pm "m08" "WAV";
  pm "m09" "mp4";
  pm "m10" " wav";
  pm "m11" "ogg";
  pd_o "do01" None None;
  pd_o "do02" (Some "wav") None;
  pd_o "do03" (Some "wav") (Some "pcm");
  pd_o "do04" None (Some "pcm");
  pd_o "do05" (Some "pcm") (Some "mp3");
  pd_o "do06" (Some "") None;
  pd_o "do07" (Some "opus") (Some "");
  pd_o "do08" (Some "flac") (Some "aac");
  pd_o "do09" None (Some "");
  pd_o "do10" (Some "PCM") None;
  pd_d "dd01" None None None;
  pd_d "dd02" (Some "linear16") None None;
  pd_d "dd03" (Some "linear16") (Some "none") None;
  pd_d "dd04" (Some "linear16") (Some "none") (Some 44100);
  pd_d "dd05" (Some "mulaw") (Some "none") None;
  pd_d "dd06" (Some "alaw") (Some "none") (Some 0);
  pd_d "dd07" (Some "mulaw") (Some "wav") None;
  pd_d "dd08" (Some "linear16") (Some "mp3") None;
  pd_d "dd09" (Some "mp3") None None;
  pd_d "dd10" (Some "opus") (Some "none") None;
  pd_d "dd11" None (Some "wav") None;
  pd_d "dd12" (Some "") None None;
  pd_d "dd13" (Some "alaw") None (Some 16000);
  pd_d "dd14" (Some "linear16") (Some "") None;
  pd_d "dd15" (Some "pcm") (Some "none") None;
  pd_d "dd16" (Some "mulaw") (Some "none") (Some (-1));
  pd_d "dd17" None (Some "none") None;
  pd_d "dd18" (Some "LINEAR16") (Some "none") None;
  ps "s01" None;
  ps "s02" (Some "");
  ps "s03" (Some "audio/L16;codec=pcm;rate=16000");
  ps "s04" (Some "RATE=8000");
  ps "s05" (Some "rate=");
  ps "s06" (Some "rate=abc");
  ps "s07" (Some "rate=12x34");
  ps "s08" (Some "xrate=5");
  ps "s09" (Some "rate=007");
  ps "s10" (Some "rate=99999999999999999999");
  ps "s11" (Some "rate=4611686018427387903");
  ps "s12" (Some "rate=4611686018427387904");
  ps "s13" (Some "rate=5;rate=9");
  ps "s14" (Some "rat=5");
  ps "s15" (Some "rate");
  ps "s16" (Some "abrate=42");
  ps "s17" (Some "rate= 5");
  ps "s18"
    (Some
       "rate=0000000000000000000000000000000000000000000000000000000000000000000000000000000005");
  ps "s19" (Some "audio/wav;rate=0");
  ps "s20" (Some "Rate=11025");
  ps "s21" (Some "rate==5");
  ps "s22" (Some "rrate=3");
  pd_g "dg01" None;
  pd_g "dg02" (Some "audio/wav");
  pd_g "dg03" (Some "audio/wav;rate=8000");
  pd_g "dg04" (Some "AUDIO/WAV");
  pd_g "dg05" (Some " audio/wav ; x");
  pd_g "dg06" (Some "audio/L16;codec=pcm;rate=16000");
  pd_g "dg07" (Some "audio/L16");
  pd_g "dg08" (Some "");
  pd_g "dg09" (Some "audio/wavx");
  pd_g "dg10" (Some "text/plain;rate=abc");
  pd_g "dg11" (Some "audio/wav;rate=0");
  pd_g "dg12" (Some ";rate=5");
  pd_g "dg13" (Some "AUDIO/L16;RATE=11025");
  pd_g "dg14" (Some "audio/wav;");
  pd_g "dg15" (Some "  audio/wav");
  pd_g "dg16" (Some "audio/wav ");
  pd_g "dg17" (Some "audio/L16;rate=99999999999999999999");
  pp "p01" "openai-speech";
  pp "p02" "google-speech";
  pp "p03" "elevenlabs-speech";
  pp "p04" "cartesia-speech";
  pp "p05" "deepgram-speech";
  pp "p06" "xai-speech";
  pp "p07" "other";
  pp "p08" "";
  pp "p09" "openai";
  pp "p10" "OpenAI-Speech";
  pg "g01" "gemini-3.8-foo-tts";
  pg "g02" "gemini-3.8-foo-tts-preview";
  pg "g03" "gemini-3.8-tts";
  pg "g04" "gemini-3.8-tts-x";
  pg "g05" "gemini-3.8-foo-ttsx";
  pg "g06" "gemini-3.8-";
  pg "g07" "gemini-3.8";
  pg "g08" "gemini-3.9-foo-tts";
  pg "g09" "xgemini-3.8-foo-tts";
  pg "g10" "gemini-3.8-a-tts-b-tts";
  pg "g11" "gemini-3.8--tts";
  pg "g12" "gemini-3.8-foo-TTS";
  pg "g13" "gemini-3.8-foo-tt";
  pg "g14" "gemini-3.8-foo-tts-";
  pg "g15" "GEMINI-3.8-foo-tts";
  pg "g16" "gemini-3.8-ttts";
  pg "g17" "gemini-3.8-x-tts";
  pg "g18" "gemini-3.8-foo-tts2";
  pga "ga01" "gemini-3.8-foo-tts";
  pga "ga02" "gemini-3.8-foo"

let pu tag route model format timestamps instructions voice stream =
  line tag
    (unsup_s
       (A.check_unsupported ~route ~model ~format ~timestamps ~instructions
          ~voice ~stream))

let puf tag ?speed ?language ?provider ?(language_allowed = false) route model
    format timestamps instructions voice stream =
  line tag
    (unsup_s
       (A.check_unsupported_full ?speed ?language ?provider ~language_allowed
          ~route ~model ~format ~timestamps ~instructions ~voice ~stream ()))

let () =
  pu "u01" "openai-speech" "tts-1" (Some "mp3") false None (Some "alloy") false;
  pu "u02" "openai-speech" "tts-1" (Some "ogg") false None None false;
  pu "u03" "openai-speech" "tts-1" None false None None false;
  pu "u04" "openai-speech" "tts-1" (Some "mp3") true None None false;
  pu "u05" "openai-speech" "tts-1" (Some "ogg") true None None false;
  pu "u06" "openai-speech" "tts-1" (Some "pcm") false (Some "be cheerful") None true;
  pu "u07" "openai-speech" "tts-1" (Some "") false None None false;
  pu "u08" "openai-speech" "tts-1" (Some "opus") false None None false;
  pu "u09" "openai-speech" "tts-1" (Some "aac") false None None false;
  pu "u10" "openai-speech" "tts-1" (Some "flac") false None None false;
  pu "u11" "openai-speech" "tts-1" (Some "wav") false None None false;
  puf "u12" ~language:(Some "en") "openai-speech" "tts-1" (Some "mp3") false None None false;
  puf "u13" ~language:(Some "en") ~language_allowed:true "openai-speech" "tts-1" (Some "mp3") false None None false;
  puf "u14" ~language:(Some "en") "openai-speech" "tts-1" (Some "ogg") true None None false;
  puf "u15" ~language:(Some "") "openai-speech" "tts-1" (Some "mp3") false None None false;
  puf "u16" ~speed:(Some 1.0) "openai-speech" "tts-1" (Some "mp3") false None None false;
  pu "u20" "google-speech" "gemini-2.5-flash-tts" (Some "pcm") false None None false;
  pu "u21" "google-speech" "gemini-3.8-flash-tts" (Some "pcm") false None None false;
  pu "u22" "google-speech" "gemini-3.8-flash-tts" (Some "pcm") false None None true;
  pu "u23" "google-speech" "gemini-3.8-flash-tts" (Some "wav") false None None true;
  pu "u24" "google-speech" "gemini-2.5-flash-tts" (Some "mp3") false None None false;
  pu "u25" "google-speech" "gemini-2.5-flash-tts" None false None None false;
  pu "u26" "google-speech" "gemini-2.5-flash-tts" (Some "pcm") true None None false;
  pu "u27" "google-speech" "gemini-2.5-flash-tts" (Some "pcm") false (Some "whisper") None false;
  puf "u28" ~speed:(Some 1.0) "google-speech" "gemini-2.5-flash-tts" (Some "pcm") false None None false;
  puf "u29" ~speed:(Some 1.0) "google-speech" "gemini-2.5-flash-tts" (Some "pcm") true (Some "x") None false;
  puf "u30" ~speed:(Some 1.0) "google-speech" "gemini-2.5-flash-tts" (Some "pcm") true None None false;
  pu "u31" "google-speech" "gemini-3.8-flash-tts" (Some "pcm") true None None false;
  pu "u32" "google-speech" "gemini-3.8-flash-tts-x" (Some "pcm") false None None false;
  pu "u33" "google-speech" "gemini-3.8-flash-ttsx" (Some "pcm") false None None false;
  pu "u34" "google-speech" "gemini-2.5-flash-tts" (Some "") false None None false;
  pu "u40" "elevenlabs-speech" "eleven_v3" (Some "mp3") false None None false;
  pu "u41" "elevenlabs-speech" "eleven_v3" (Some "wav") false None None true;
  pu "u42" "elevenlabs-speech" "eleven_v3" (Some "wav") false None None false;
  pu "u43" "elevenlabs-speech" "eleven_v3" (Some "mp3") false (Some "x") None true;
  pu "u44" "elevenlabs-speech" "eleven_v3" (Some "opus") true None None true;
  pu "u45" "cartesia-speech" "sonic-3" (Some "pcm") false None None true;
  pu "u46" "cartesia-speech" "sonic-3" (Some "wav") false None None true;
  pu "u47" "cartesia-speech" "sonic-3" (Some "wav") true None None false;
  pu "u48" "cartesia-speech" "sonic-3" (Some "wav") false None None false;
  pu "u49" "cartesia-speech" "sonic-3" (Some "opus") false None None false;
  pu "u50" "cartesia-speech" "sonic-3" None false None None true;
  pu "u51" "cartesia-speech" "sonic-3" (Some "mp3") true (Some "x") None false;
  pu "u52" "cartesia-speech" "sonic-3" (Some "opus") true None None false;
  pu "u53" "deepgram-speech" "aura-2" (Some "mp3") false None None false;
  pu "u54" "deepgram-speech" "aura-2" None false None (Some "aura-asteria-en") false;
  puf "u55" ~language:(Some "en") "deepgram-speech" "aura-2" None false None (Some "v") false;
  puf "u56" ~language:(Some "en") "deepgram-speech" "aura-2" None false None None false;
  pu "u57" "deepgram-speech" "aura-2" None true (Some "x") None false;
  pu "u58" "deepgram-speech" "aura-2" None true None None false;
  pu "u59" "xai-speech" "grok-tts" (Some "mulaw") false None None false;
  pu "u60" "xai-speech" "grok-tts" (Some "opus") false None None false;
  pu "u61" "xai-speech" "grok-tts" None false (Some "x") None false;
  pu "u62" "xai-speech" "grok-tts" (Some "alaw") false None None false;
  pu "u63" "unknown-speech" "m" (Some "ogg") true (Some "x") (Some "v") true;
  puf "u64" ~speed:(Some 1.0) ~language:(Some "en") ~provider:"custom" "openai-speech" "tts-1" (Some "mp3") false None None false;
  puf "u65" ~provider:"custom" "deepgram-speech" "aura-2" None true None None false;
  puf "u66" ~provider:"custom" "unknown-speech" "m" None true None None false;
  puf "u67" ~provider:"" "xai-speech" "grok-tts" (Some "opus") false None None false;
  puf "u68" ~speed:None "google-speech" "gemini-2.5-flash-tts" (Some "pcm") false None None false;
  puf "u69" ~language:None "openai-speech" "tts-1" (Some "mp3") false None None false

let pv tag bits = line tag (b2s (A.valid_speed (Some (Int64.float_of_bits bits))))

let () =
  line "v01" (b2s (A.valid_speed None));
  pv "v02" 0x0000000000000000L;
  pv "v03" 0x8000000000000000L;
  pv "v04" 0x3ff0000000000000L;
  pv "v05" 0x3fe0000000000000L;
  pv "v06" 0xbff0000000000000L;
  pv "v07" 0x7ff0000000000000L;
  pv "v08" 0xfff0000000000000L;
  pv "v09" 0x7ff8000000000000L;
  pv "v10" 0xfff8000000000000L;
  pv "v11" 0x0000000000000001L;
  pv "v12" 0x7fefffffffffffffL;
  pv "v13" 0x3ff0000000000001L

let ph tag value =
  line tag
    (match A.parse_usage_header value with
     | Some f -> hex64 f
     | None -> "none")

let phs tag value = ph tag (Some value)

let () =
  ph "h01" None;
  phs "h02" "";
  phs "h03" " ";
  phs "h04" "0";
  phs "h05" "-0";
  phs "h06" "1.5";
  phs "h07" " 2.5 ";
  phs "h08" "-1";
  phs "h09" "abc";
  phs "h10" "inf";
  phs "h11" "nan";
  phs "h12" "1e3";
  phs "h13" "0x1p4";
  phs "h14" "0x1.8";
  phs "h15" "1_000.5";
  phs "h16" ".5";
  phs "h17" "5.";
  phs "h18" "1e";
  phs "h19" "1e10000";
  phs "h20" "5e-324";
  phs "h21" "2.4703282292062327e-324";
  phs "h22" "2.4703282292062328e-324";
  phs "h23" "0.1";
  phs "h24" "1e23";
  phs "h25" "9007199254740993";
  phs "h26" "4503599627370496.5";
  phs "h27" "4503599627370497.5";
  phs "h28" "2.2250738585072011e-308";
  phs "h29" "1.7976931348623157e308";
  phs "h30" "1.7976931348623159e308";
  phs "h31" "0x1.fffffffffffffp1023";
  phs "h32" "0x1p-1074";
  phs "h33" "0x1p-1075";
  phs "h34" "0x1.8p-1075";
  phs "h35" "0x1p1024";
  phs "h36" " 1";
  phs "h37" "1 ";
  phs "h38" "+1.5";
  phs "h39" "+.5";
  phs "h40" "-.5"

let () =
  phs "h41" "007";
  phs "h42" "0e999999";
  phs "h43" "1e-400";
  phs "h44" "3.141592653589793238462643383279";
  phs "h45" "123456789012345678901234567890";
  phs "h46" "0x0001p4";
  phs "h47" "0X1P3";
  phs "h48" "infinity";
  phs "h49" "Infinity";
  phs "h50" "-inf";
  phs "h51" "1e5_0";
  phs "h52" "0x1_0p3";
  phs "h53" "2.5e-324";
  phs "h54" "1e-323";
  phs "h55" "0x0.fffffffffffffp-1022";
  phs "h56" "0x1.fffffffffffff8p1023";
  phs "h57" "9007199254740992.5";
  phs "h58" "18446744073709551616";
  phs "h59" "0.30000000000000004";
  phs "h60" "1.0000000000000002";
  phs "h61" "5e-3240";
  phs "h62" "4.9406564584124654e-324";
  phs "h63" "1e100000000000000000000";
  phs "h64" "1e-100000000000000000000";
  phs "h65" "0.0e-999";
  phs "h66"
    "179769313486231570814527423731704356798070567525844996598917476803157260780028538760589558632766878171540458953514382464234321326889464182768467546703537516986049910576551282076245490090389328944075868508455133942304583236903222948165808559332123348274797826204144723168738177180919299881250404026184124858368";
  phs "h67"
    "0.179769313486231570814527423731704356798070567525844996598917476803157260780028538760589558632766878171540458953514382464234321326889464182768467546703537516986049910576551282076245490090389328944075868508455133942304583236903222948165808559332123348274797826204144723168738177180919299881250404026184124858368e309";
  phs "h68" "1__0";
  phs "h69" "_1";
  phs "h70" "1_";
  phs "h71" "1_.0";
  phs "h72" "1._0";
  phs "h73" "1e_3";
  phs "h74" "1_e3";
  phs "h75" "0x_10p3";
  phs "h76" "0x1._8p1";
  phs "h77" "0x";
  phs "h78" "0xp3";
  phs "h79" "0x1p";
  phs "h80" ".";
  phs "h81" "-.";
  phs "h82" "1.e3";
  phs "h83" ".e3";
  phs "h84" "0x1.00000000000008p0";
  phs "h85" "0x1.0000000000000fp0";
  phs "h86" "2.470328229206232720882e-324";
  phs "h87" "9.881312916824931e-324";
  phs "h88" "0x1p-1022";
  phs "h89" "i_nf";
  phs "h90" "_inf";
  phs "h91" "n_an";
  phs "h92" "0_x1p3";
  phs "h93" "-_1";
  phs "h94" "1_e_3";
  phs "h95" "e3";
  phs "h96" "_";
  phs "h97" "0x.8";
  phs "h98" "0x1.";
  phs "h99" "0x1.p3";
  phs "h100" "0x.8p";
  phs "h101" "0b101";
  phs "h102" "nan(123)";
  phs "h103" "nan()";
  phs "h104" "nan(abc)";
  phs "h105" "nan(1";
  phs "h106" "- 1";
  phs "h107" "1e++3";
  phs "h108" "0x1P-2";
  phs "h109" "0xabcdefp0";
  phs "h110" "infinit";
  phs "h111" "nanx";
  phs "h112" "0x1p+3";
  phs "h113" "1_0e1_0";
  phs "h114" "0x10.8";
  phs "h115" "0x1p999999999999999999";
  phs "h116" "0x1p-999999999999999999";
  phs "h117" "-0.0";
  phs "h118" "17976931348623158e292";
  phs "h119" "4e-324";
  phs "h120" "1e-324";
  phs "h121" "1.5e-324";
  phs "h122" "2.4e-324";
  phs "h123" "7.4e-324";
  phs "h124" "0x3p-1076";
  phs "h125" "0x2p-1076";
  phs "h126" "0x1.0000000000001p0";
  phs "h127" "0x1.00000000000018p0";
  ph "h128" (Some "\x0b1");
  ph "h129" (Some "1\x0b");
  ph "h130" (Some "\x0c1.5\x0c");
  ph "h131" (Some "\t 2.5");
  phs "h132" "2e308";
  phs "h133" "0x0p0";
  phs "h134" "-0x0";
  phs "h135" "9007199254740993.5";
  phs "h136" "0x1.00000000000004p0"

let pc_o tag frame = line tag (err_s (A.classify_openai_frame frame))
let pc_c tag frame = line tag (err_s (A.classify_cartesia_frame frame))
let pc_g tag body = line tag (err_s (A.classify_google_body body))

let () =
  pc_o "co01" {|{"type":"speech.audio.delta","audio":"SGVsbG8="}|};
  pc_o "co02" {|{"type":"speech.audio.delta","audio":"SGVsbG8!"}|};
  pc_o "co03" {|{"type":"speech.audio.delta","audio":""}|};
  pc_o "co04" {|{"type":"speech.audio.delta"}|};
  pc_o "co05" {|{"type":"speech.audio.delta","audio":42}|};
  pc_o "co06" {|{"type":"speech.audio.done"}|};
  pc_o "co07" {|{"audio":"AA"}|};
  pc_o "co08" {|{"type":3,"audio":"AA"}|};
  pc_o "co09" "{";
  pc_o "co10" "";
  pc_o "co11" "null";
  pc_o "co12" "[]";
  pc_o "co13" {|{"type":"speech.audio.delta","audio":"AB-_"}|};
  pc_o "co14" {|{"type":"speech.audio.delta","audio":"A\nB"}|};
  pc_o "co15" {|{"type":"x","type":"speech.audio.delta","audio":"AA"}|};
  pc_o "co16" {|{"type":"speech.audio.delta","type":"x","audio":"AA"}|};
  pc_o "co17" {|{"type":"speech.audio.delta",/*c*/"audio":"AA"}|};
  pc_o "co18" {|{"type":"speech.audio.delta","audio":"AA",}|};
  pc_o "co19" "\xef\xbb\xbf{\"type\":\"speech.audio.delta\",\"audio\":\"AA\"}";
  pc_o "co20" {|{"type":"speech.audio.delta","audio":"A=A="}|};
  pc_o "co21" {|{"type":"speech.audio.delta","audio":"\u0041\u0042"}|};
  pc_o "co22" {|{"type":"speech.audio.delta","audio":true}|};
  pc_o "co23" "42";
  pc_o "co24" "\"speech.audio.delta\"";
  pc_o "co25" "//x\n{\"type\":\"speech.audio.delta\",\"audio\":\"AA\"}";
  pc_o "co26" {|{"type":"speech.audio.delta","audio":"AA AA"}|};
  pc_o "co27" {|{"type":"speech.audio.delta","audio":["AA"]}|};
  pc_o "co28" {| { "type" : "speech.audio.delta" , "audio" : "QUJD" } |};
  pc_c "cc01" {|{"type":"error","title":"Bad","message":"nope"}|};
  pc_c "cc02" {|{"type":"error"}|};
  pc_c "cc03" {|{"type":"error","title":3,"message":null}|};
  pc_c "cc04" {|{"type":"data","data":"AA"}|};
  pc_c "cc05" "{";
  pc_c "cc06" "null";
  pc_c "cc07" {|{"type":"error","title":"T\u00e9","message":"m\n"}|};
  pc_c "cc08" {|{"type":"data","type":"error","message":"m"}|};
  pc_c "cc09" {|{"type":"error","title":"","message":""}|};
  pc_c "cc10" "[]";
  pc_c "cc11" {|{"type":"error","message":"only"}|};
  pc_c "cc12" {|{"type":"error","title":"a\"b","message":"c"}|};
  pc_c "cc13" {|{"type":"error","title":"T","message":"m","extra":1}|};
  pc_g "cg01" {|{"promptFeedback":{"blockReason":"SAFETY"}}|};
  pc_g "cg02" {|{"promptFeedback":{"blockReason":null}}|};
  pc_g "cg03" {|{"promptFeedback":{}}|};
  pc_g "cg04" {|{"promptFeedback":"x"}|};
  pc_g "cg05" {|{"candidates":[]}|};
  pc_g "cg06" "{";
  pc_g "cg07" {|{"promptFeedback":{"blockReason":false}}|};
  pc_g "cg08" {|{"promptFeedback":{"blockReason":0}}|};
  pc_g "cg09" "null";
  pc_g "cg10" {|{"promptFeedback":{"blockReason":"X","safetyRatings":[]}}|};
  pc_g "cg11" {|{"promptFeedback":null}|};
  pc_g "cg12" {|{"promptFeedback":[]}|};
  pc_g "cg13" "";
  pc_g "cg14" {|{"promptFeedback":{"blockReason":""}}|}

let pr tag chunks =
  let records = A.records_of_chunks chunks in
  line tag
    (Printf.sprintf "n=%d ev=%s" (List.length records)
       (String.concat "," (A.event_types_of_records records)));
  List.iteri
    (fun i (r : A.record) ->
      let rtag = tag ^ "r" ^ string_of_int i in
      line rtag
        (Printf.sprintf "audio %s items=%d" (payload r.audio_base64)
           (List.length r.items));
      List.iteri
        (fun j (it : A.timestamp_item) ->
          line (rtag ^ "i" ^ string_of_int j)
            (Printf.sprintf "text=%S start=%s end=%s" it.text
               (hex64 it.start_seconds) (hex64 it.end_seconds)))
        r.items)
    records

let () =
  pr "r01"
    [ "{\"audio_base64\":\"QUJD\",\"alignment\":{\"characters\":[\"a\",\"b\",\"c\"],\"character_start_times_seconds\":[0.0,0.5,1.25],\"character_end_times_seconds\":[0.5,1.25,2.0]}}\n" ];
  pr "r02"
    [ "{\"audio_base64\":\"QUJD\",\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[0.0],\"character_end_times_seconds\":[0.5]}}" ];
  pr "r03" [ "{\"audio_base64\":\"QQ==\"}\n{\"audio_base64\":\"UQ==\"}\n" ];
  pr "r04" [ "{\"audio_base64\":\"QU"; "JD\"}\n" ];
  pr "r05"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"x\"],\"character_start_times_seconds\":[1.";
      "25],\"character_end_times_seconds\":[2"; ".5]}}\n" ];
  pr "r06" [ "{\"audio_base64\":\"QQ==\"}\r\n{\"audio_base64\":\"UQ==\"}\r\n" ];
  pr "r07" [ "{\"audio_base64\":\"QQ==\"}\nnot json\n{\"audio_base64\":\"UQ==\"}\n" ];
  pr "r08" [ "\n   \n{\"audio_base64\":\"QQ==\"}\n\n" ];
  pr "r09"
    [ "{\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[0.1],\"character_end_times_seconds\":[0.2]}}\n" ];
  pr "r10"
    [ "{\"audio_base64\":42,\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[0.1],\"character_end_times_seconds\":[0.2]}}\n" ];
  pr "r11" [ "{\"audio_base64\":\"QQ==\"}\n" ];
  pr "r12" [ "{\"audio_base64\":\"QQ==\",\"alignment\":null}\n" ];
  pr "r13"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\",1,\"b\",null,\"c\"],\"character_start_times_seconds\":[0.1,\"x\",0.3],\"character_end_times_seconds\":[0.2,true,0.4,0.5]}}\n" ];
  pr "r14"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[0.1,0.2,0.3],\"character_end_times_seconds\":[0.9,1.9]}}\n" ];
  pr "r15"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[],\"character_start_times_seconds\":[0.1],\"character_end_times_seconds\":[0.2]}}\n" ];
  pr "r16"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":\"abc\",\"character_start_times_seconds\":[0.1],\"character_end_times_seconds\":[0.2]}}\n" ];
  pr "r17" [ "{\"audio_base64\":\"QQ==\",\"alignment\":[]}\n" ];
  pr "r18" [ "42\n" ];
  pr "r19" [ "null\n" ];
  pr "r20" [ "\"str\"\n" ];
  pr "r21"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\",\"b\",\"c\"],\"character_start_times_seconds\":[0,1,2],\"character_end_times_seconds\":[1,2,3]}}\n" ];
  pr "r22"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\",\"b\",\"c\"],\"character_start_times_seconds\":[1e2,2.5e-1,-0.5],\"character_end_times_seconds\":[1e-3,0.30000000000000004,1e23]}}\n" ];
  pr "r23"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"\\u00e9\",\"\\u4e2d\",\"\\ud83d\\ude00\"],\"character_start_times_seconds\":[0,0.1,0.2],\"character_end_times_seconds\":[0.1,0.2,0.3]}}\n" ];
  pr "r24" [ "{\"audio_base64\":\"QQ==\",\"audio_base64\":\"UQ==\"}\n" ];
  pr "r25" [ "{\"audio_base64\":\"QQ==\"}\n{\"audio_base64\":\"UQ==\"}" ];
  pr "r26" [];
  pr "r27" [ ""; "{\"audio_base64\":\"QQ==\"}\n"; "" ];
  pr "r28" [ "   {\"audio_base64\":\"QQ==\"}   \n" ];
  pr "r29"
    [ "{\"audio_base64\":\"QQ==\",/*x*/\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[0],\"character_end_times_seconds\":[1]}}\n" ];
  pr "r30"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\",\"b\"],\"character_start_times_seconds\":[1e23,0.1],\"character_end_times_seconds\":[2.2250738585072011e-308,5e-324]}}\n" ];
  pr "r31" [ "{\"audio_base64\":\"QQ==\"}\n{\"audio_base64\":\"UQ==\"}\n{\"audio_base64\":\"WQ==\"}\n" ];
  pr "r32"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[[\"a\"],\"b\"],\"character_start_times_seconds\":[0.7],\"character_end_times_seconds\":[0.8],\"extra\":true}}\n" ];
  pr "r33"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\",\"b\"],\"character_start_times_seconds\":[\"x\",null],\"character_end_times_seconds\":[{},[]]}}\n" ];
  pr "r34"
    [ "{\"audio_base64\":\"Q\\nQ\",\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[0],\"character_end_times_seconds\":[1]}}\n" ];
  pr "r35" [ "{\"audio_base64\":\"QQ==\"}"; "\n" ];
  pr "r36"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[5e-324],\"character_end_times_seconds\":[1e-323]}}\n" ];
  pr "r37"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\"],\"character_start_times_seconds\":[1e999],\"character_end_times_seconds\":[-1e999]}}\n" ];
  pr "r38"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"a\",\"b\"],\"character_start_times_seconds\":[9007199254740993,4503599627370496.5],\"character_end_times_seconds\":[0,0]}}\n" ];
  pr "r39" [ "{\"audio_base64\":\"QQ==\"}\n{\"audio_base64\":\"U"; "Q==\"}\n" ];
  pr "r40"
    [ "{\"audio_base64\":\"QQ==\",\"alignment\":{\"characters\":[\"\\u0041\\u0042\"],\"character_start_times_seconds\":[0],\"character_end_times_seconds\":[1]}}\n" ]
