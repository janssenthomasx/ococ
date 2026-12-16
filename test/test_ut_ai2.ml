(* Ported from opencode packages/ai/test (read as text only):
   cache-policy.test.ts (pure applyCachePolicy placements; the
   compileRequest wire cases for Anthropic/Bedrock/Alibaba/
   DigitalOcean/Vertex/messages gateways reduce to the same
   placements + explicit targets), media-input.test.ts,
   image-sizing.test.ts, auth.test.ts, error-partial.test.ts
   (pure fold/partial parts; Effect/TestLLM harness not ported). *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

(* ---------- image-sizing.test.ts ---------- *)

let () =
  let open Provider_media in
  let gpt =
    limits ~max_edge:3840 ~min_pixels:655_360 ~max_pixels:8_294_400
      ~max_ratio:3. 16
  in
  let shape ?aspect ?resolution () = { aspect; resolution } in
  let eq name expected actual =
    check name (expected = (actual.width, actual.height))
  in
  eq "sizing default" (1024, 1024) (fit (shape ()) (limits 16));
  eq "sizing 16:9" (1360, 768) (fit (shape ~aspect:"16:9" ()) gpt);
  eq "sizing 9:16 2K" (1536, 2736)
    (fit (shape ~aspect:"9:16" ~resolution:"2K" ()) gpt);
  eq "sizing 1:1 0.5K" (512, 512)
    (fit (shape ~aspect:"1:1" ~resolution:"0.5K" ()) (limits 16));
  eq "sizing 16:9 4K cap" (3840, 2160)
    (fit (shape ~aspect:"16:9" ~resolution:"4K" ()) gpt);
  eq "sizing 1:1 4K pixels" (2880, 2880)
    (fit (shape ~aspect:"1:1" ~resolution:"4K" ()) gpt);
  eq "sizing 1:1 0.5K min pixels" (816, 816)
    (fit (shape ~aspect:"1:1" ~resolution:"0.5K" ()) gpt);
  eq "sizing 4:1 ratio cap" (1776, 592) (fit (shape ~aspect:"4:1" ()) gpt);
  eq "sizing maxPixels" (2720, 1536)
    (fit
       (shape ~aspect:"16:9" ~resolution:"2K" ())
       (limits ~max_pixels:(2048 * 2048) 16));
  eq "sizing min/max edge" (1824, 1024)
    (fit (shape ~aspect:"16:9" ()) (limits ~min_edge:1024 ~max_edge:2048 32));
  let standard =
    [
      { width = 1024; height = 1024 };
      { width = 1536; height = 1024 };
      { width = 1024; height = 1536 };
    ]
  in
  let nearest_eq name expected actual =
    check name
      (match actual with
       | Some s -> (s.width, s.height) = expected
       | None -> false)
  in
  nearest_eq "nearest 16:9" (1536, 1024)
    (nearest (shape ~aspect:"16:9" ()) standard);
  nearest_eq "nearest 3:4" (1024, 1536)
    (nearest (shape ~aspect:"3:4" ()) standard);
  nearest_eq "nearest 0.5K" (512, 512)
    (nearest (shape ~resolution:"0.5K" ())
       (List.map (fun e -> { width = e; height = e }) [ 256; 512; 1024 ]))

(* ---------- media-input.test.ts ---------- *)

let () =
  let module M = Ai_core.Media in
  let png = "\x89PNG\r\n\x1a\n\x00\x00\x00\x00" in
  let png_b64 = M.base64_encode png in
  (* passes assets through *)
  let asset = M.url "https://example.test/a.png" in
  check "media passthrough" (M.make (M.Asset asset) == asset);
  (* sniffs bytes *)
  let sniffed = M.make (M.Bytes_input png) in
  check "media sniff bytes"
    (sniffed.source = M.Bytes { data = png; media_type = "image/png" });
  check "media explicit type wins"
    ((M.make ~media_type:"application/x-thing" (M.Bytes_input "\x01\x02\x03"))
       .media_type
     = "application/x-thing");
  (* data URLs *)
  let data_url = M.make (M.String_input ("data:image/png;base64," ^ png_b64)) in
  check "media data url"
    (data_url.source = M.Base64 { data = png_b64; media_type = "image/png" });
  check "media data url webp"
    ((M.make (M.Url_input ("data:image/webp;base64," ^ png_b64))).media_type
     = "image/webp");
  check "media data url any case"
    ((M.make (M.String_input ("DATA:image/png;base64," ^ png_b64))).media_type
     = "image/png");
  (* http(s) and other URLs stay url sources *)
  check "media https url"
    ((M.make ~media_type:"image/png"
        (M.String_input "https://example.test/a.png"))
       .source
     = M.Url
         {
           url = "https://example.test/a.png";
           media_type = Some "image/png";
           expires_at = None;
         });
  check "media gs url"
    ((M.make (M.Url_input "gs://bucket/a.pdf")).source
     = M.Url { url = "gs://bucket/a.pdf"; media_type = None; expires_at = None });
  (* other strings are base64, sniffed *)
  check "media bare base64 sniff"
    ((M.make (M.String_input png_b64)).source
     = M.Base64 { data = png_b64; media_type = "image/png" });
  check "media bare base64 typed"
    ((M.make ~media_type:"application/pdf" (M.String_input "AQID")).media_type
     = "application/pdf");
  (* mediaType required when undetectable *)
  let throws name f =
    check name (try ignore (f ()); false with M.Invalid _ -> true)
  in
  throws "media unknown bytes throws" (fun () ->
      M.make (M.Bytes_input "\x01\x02\x03"));
  throws "media unknown base64 throws" (fun () -> M.make (M.String_input "AQID"));
  throws "media non-base64 data url throws" (fun () ->
      M.make (M.String_input "data:text/plain,hello"));
  throws "media path string throws ai.file" (fun () ->
      M.make ~media_type:"image/png" (M.String_input "./photo.png"));
  (* plain file input shapes *)
  check "media part bytes"
    ((M.make (M.Bytes_input png)).media_type = "image/png");
  check "media part base64 pdf"
    ((M.make ~media_type:"application/pdf" (M.String_input "AQID")).source
     = M.Base64 { data = "AQID"; media_type = "application/pdf" });
  (* detectMediaType containers *)
  check "detect jpeg" (M.detect_media_type "\xff\xd8\xff\xe0" = Some "image/jpeg");
  check "detect gif" (M.detect_media_type "GIF89a" = Some "image/gif");
  check "detect webp"
    (M.detect_media_type "RIFF\x00\x00\x00\x00WEBP" = Some "image/webp");
  check "detect wav"
    (M.detect_media_type "RIFF\x00\x00\x00\x00WAVE" = Some "audio/wav");
  check "detect pdf" (M.detect_media_type "%PDF-1.7" = Some "application/pdf");
  check "detect flac" (M.detect_media_type "fLaC" = Some "audio/flac");
  check "detect unknown" (M.detect_media_type "\x01\x02\x03" = None);
  check "kind document" (M.kind_of "application/pdf" = "document");
  check "kind other" (M.kind_of "application/zip" = "other");
  check "extension alias" (M.media_type_extension "audio/x-wav" = Some "wav");
  check "file media type ext"
    (M.file_media_type "\x01\x02" "notes.md" = Some "text/markdown");
  (* fromToolFile: declared mime wins *)
  check "tool file mime wins"
    ((M.from_tool_file ~uri:("data:image/png;base64," ^ png_b64)
        ~mime:"image/jpeg")
       .media_type
     = "image/jpeg");
  (* inline *)
  check "inline base64"
    (M.inline data_url
     = Some ("image/png", png_b64, "data:image/png;base64," ^ png_b64));
  check "inline url none" (M.inline asset = None)

(* ---------- auth.test.ts ---------- *)

let () =
  let module A = Ai_core.Auth in
  let secret = Ai_core.Secret.make "sk-fixture" in
  check "secret redacted" (Ai_core.Secret.to_string secret = "<redacted>");
  check "secret json redacted"
    (Json.to_string (Json.Object [ ("secret", Ai_core.Secret.to_json secret) ])
     = "{\"secret\":\"<redacted>\"}");
  check "secret value" (Ai_core.Secret.value secret = "sk-fixture");
  let base = [ ("x-existing", "yes") ] in
  let env_of pairs name = List.assoc_opt name pairs in
  let applied name definition =
    match definition.A.apply base with
    | Ok headers -> headers
    | Error e -> failwith ("FAIL: " ^ name ^ " " ^ e.A.message)
  in
  (* config credential as bearer *)
  let headers =
    applied "config bearer"
      (A.credential_bearer
         (A.config ~env:(env_of [ ("OPENAI_API_KEY", "sk-fixture") ])
            "OPENAI_API_KEY"))
  in
  check "config bearer header"
    (A.get_header headers "authorization" = Some "Bearer sk-fixture"
     && A.get_header headers "x-existing" = Some "yes");
  (* fallback between credential sources *)
  let headers =
    applied "credential fallback"
      (A.credential_header
         (A.credential_or_else
            (A.config ~env:(env_of []) "PRIMARY_KEY")
            (A.optional (Some "fallback-key")))
         "x-api-key")
  in
  check "credential fallback header"
    (A.get_header headers "x-api-key" = Some "fallback-key");
  (* composes header auth in sequence *)
  let headers =
    applied "andThen"
      (A.and_then (A.header "x-tenant-id" "tenant-1") (A.bearer "gateway-token"))
  in
  check "andThen headers"
    (A.get_header headers "x-tenant-id" = Some "tenant-1"
     && A.get_header headers "authorization" = Some "Bearer gateway-token");
  (* direct secret as custom header *)
  let headers = applied "direct header" (A.header "api-key" "direct-key") in
  check "direct header value" (A.get_header headers "api-key" = Some "direct-key");
  (* fallback between full auth values *)
  let headers =
    applied "auth fallback"
      (A.or_else
         (A.credential_bearer
            (A.config ~env:(env_of []) "OPENAI_API_KEY"))
         (A.bearer "supplied"))
  in
  check "auth fallback header"
    (A.get_header headers "authorization" = Some "Bearer supplied");
  (* missing config credential names the variable *)
  (match
     (A.credential_bearer (A.config ~env:(env_of []) "OPENAI_API_KEY")).A.apply
       base
   with
   | Error e ->
       let tag, message = A.to_ai_error e in
       check "missing config tag" (tag = "Authentication");
       check "missing config message"
         (let needle = "OPENAI_API_KEY is not set" in
          let rec go i =
            i + String.length needle <= String.length message
            && (String.sub message i (String.length needle) = needle
                || go (i + 1))
          in
          go 0)
   | Ok _ -> check "missing config errors" false);
  (* none leaves auth untouched *)
  let headers = applied "none" A.none in
  check "none untouched"
    (A.get_header headers "authorization" = None
     && A.get_header headers "x-existing" = Some "yes");
  (* Authorization prefix default regardless of casing *)
  let format = A.api_key ~header:"Authorization" [ "MY_KEY" ] in
  check "apiKey prefix bearer" (format.A.prefix = "Bearer ");
  check "apiKey prefix explicit empty"
    ((A.api_key ~header:"Authorization" ~prefix:"" [ "MY_KEY" ]).A.prefix = "");
  let headers =
    applied "fromAuthentication"
      (A.from_authentication ~env:(env_of []) format (Some (Some "sk-test")))
  in
  check "fromAuthentication header"
    (A.get_header headers "authorization" = Some "Bearer sk-test");
  (* apiKey:false sends no credential (keyless-auth.test.ts core) *)
  let headers =
    applied "keyless"
      (A.from_authentication ~env:(env_of [ ("MY_KEY", "env-key") ]) format
         (Some None))
  in
  check "keyless no authorization"
    (A.get_header headers "authorization" = None);
  (* missing key names apiKey *)
  (match
     (A.from_authentication ~env:(env_of []) format None).A.apply base
   with
   | Error e ->
       check "missing apiKey message"
         (e.A.message = "Missing auth credential: apiKey"
          || e.A.message = "MY_KEY is not set")
   | Ok _ -> check "missing apiKey errors" false);
  (* redacted placeholder is not a credential *)
  (match (A.bearer "<redacted>").A.apply base with
   | Error e ->
       check "placeholder message"
         (e.A.message
          = "The API key is the \"<redacted>\" placeholder a printed key \
             leaves")
   | Ok _ -> check "placeholder errors" false)

(* ---------- cache-policy.test.ts (pure placements) ---------- *)

let () =
  let module C = Ai_core.Cache_policy in
  let part kind = { C.kind; cache = None } in
  let text_part = part "text" in
  let msg role = { C.role; content = [ text_part ]; marker = false } in
  let tool name = C.Tool { name; cache = None } in
  let request ?cache ?(explicit = C.Explicit_all) () =
    {
      C.tools = [ tool "t1" ];
      system = [ text_part; text_part ];
      messages = [ msg "user"; msg "assistant"; msg "user" ];
      cache;
      explicit;
    }
  in
  let placements applied =
    let tools_marked =
      match applied.C.tools with
      | [ C.Tool t ] -> t.cache <> None
      | _ -> false
    in
    let system_marked =
      List.length (List.filter (fun (p : C.part) -> p.C.cache <> None) applied.C.system)
    in
    let messages_marked =
      List.filter_map
        (fun (i, m) ->
          if List.exists (fun (p : C.part) -> p.C.cache <> None) m.C.content then Some i
          else None)
        (List.mapi (fun i m -> (i, m)) applied.C.messages)
    in
    (tools_marked, system_marked, messages_marked)
  in
  let obj ?tools ?system ?messages ?ttl () =
    C.Object { tools; system; messages; ttl }
  in
  (* placementCases table *)
  let cases =
    [
      ("undefined", None, (true, 2, [ 2 ]));
      ("auto", Some C.Auto, (true, 2, [ 2 ]));
      ("none", Some C.None_policy, (false, 0, []));
      ("ttl only", Some (obj ~ttl:"1h" ()), (true, 2, [ 2 ]));
      ("tools false", Some (obj ~tools:false ()), (false, 2, [ 2 ]));
      ("system false", Some (obj ~system:false ()), (true, 0, [ 2 ]));
      ( "messages false",
        Some (obj ~messages:None ()),
        (true, 2, []) );
      ( "tools+system false",
        Some (obj ~tools:false ~system:false ()),
        (false, 0, [ 2 ]) );
      ( "full explicit",
        Some
          (obj ~tools:false ~system:true
             ~messages:(Some C.Latest_assistant) ~ttl:"1h" ()),
        (false, 2, [ 1 ]) );
    ]
  in
  List.iter
    (fun (name, cache, expected) ->
      check ("cache placement " ^ name)
        (placements (C.apply (request ?cache ())) = expected))
    cases;
  (* single system block dedupes, tail still marked *)
  let single =
    C.apply
      {
        C.tools = [];
        system = [ text_part ];
        messages = [ msg "user" ];
        cache = None;
        explicit = C.Explicit_all;
      }
  in
  check "cache single system"
    (List.length (List.filter (fun (p : C.part) -> p.C.cache <> None) single.C.system)
     = 1
     && placements single = (false, 1, [ 0 ]));
  (* no explicit cache: policy is a no-op (OpenAI/Gemini) *)
  let noop = request ~explicit:C.No_explicit () in
  check "cache no explicit noop" (C.apply noop = noop);
  check "cache none noop reference"
    (C.apply (request ~cache:C.None_policy ()) = request ~cache:C.None_policy ());
  (* Qwen targets: system+messages, never tools *)
  check "cache qwen placements"
    (placements (C.apply (request ~explicit:C.qwen ())) = (false, 2, [ 2 ]));
  (* gatewayCache by model id *)
  check "gateway anthropic" (C.gateway_cache "anthropic/claude" = C.Explicit_all);
  check "gateway alias anthropic"
    (C.gateway_cache "~anthropic/claude-sonnet-latest" = C.Explicit_all);
  check "gateway qwen" (C.gateway_cache "qwen/qwen3" = C.qwen);
  check "gateway alibaba qwen" (C.gateway_cache "alibaba/qwen3" = C.qwen);
  check "gateway other" (C.gateway_cache "openai/gpt" = C.No_explicit);
  (* ttl flows to hints *)
  let ttl_applied = C.apply (request ~cache:(obj ~ttl:"1h" ()) ()) in
  check "cache ttl hint"
    (match ttl_applied.C.system with
     | p :: _ -> p.C.cache = Some { C.ttl = Some "1h" }
     | [] -> false);
  (* tail: 2 marks last two boundaries *)
  let tail2 =
    C.apply
      {
        C.tools = [];
        system = [];
        messages = [ msg "user"; msg "assistant"; msg "user"; msg "assistant" ];
        cache = Some (obj ~messages:(Some (C.Tail 2)) ());
        explicit = C.Explicit_all;
      }
  in
  check "cache tail 2" (placements tail2 = (false, 0, [ 2; 3 ]));
  (* latest-assistant *)
  check "cache latest assistant"
    (placements
       (C.apply (request ~cache:(obj ~messages:(Some C.Latest_assistant) ()) ()))
     = (true, 2, [ 1 ]));
  (* manual hints preserved and count against the 4 cap *)
  let manual = { C.kind = "text"; cache = Some { C.ttl = Some "1h" } } in
  let capped =
    C.apply
      {
        C.tools = [ tool "t1" ];
        system = [ text_part; manual; text_part ];
        messages = [ msg "user" ];
        cache = Some C.Auto;
        explicit = C.Explicit_all;
      }
  in
  check "cache cap 4 with manual"
    (C.count_hints capped = 4
     && (match capped.C.system with
         | [ _; m; _ ] -> m.C.cache = Some { C.ttl = Some "1h" }
         | _ -> false)
     && placements capped = (true, 3, []));
  check "cache apply idempotent at cap" (C.apply capped = capped);
  (* namespace: mark final leaf only *)
  let ns =
    C.apply
      {
        C.tools =
          [
            C.Namespace
              { name = "crm"; tools = [ tool "lookup"; tool "orders" ] };
          ];
        system = [];
        messages = [ msg "user" ];
        cache = Some (obj ~tools:true ());
        explicit = C.Explicit_all;
      }
  in
  check "cache namespace leaf"
    (match ns.C.tools with
     | [ C.Namespace { tools = [ C.Tool a; C.Tool b ]; _ } ] ->
         a.cache = None && b.cache <> None
     | _ -> false);
  (* non-cacheable parts skipped *)
  let compaction = part "compaction" in
  let mixed =
    C.apply
      {
        C.tools = [];
        system = [];
        messages =
          [
            {
              C.role = "assistant";
              content = [ part "tool-call"; compaction ];
              marker = false;
            };
          ];
        cache = Some (obj ~messages:(Some C.Latest_assistant) ());
        explicit = C.Explicit_all;
      }
  in
  check "cache skips compaction part"
    (match mixed.C.messages with
     | [ m ] -> (
         match m.C.content with
         | [ call; comp ] -> call.C.cache <> None && comp = compaction
         | _ -> false)
     | _ -> false);
  let compaction_only =
    {
      C.tools = [];
      system = [];
      messages =
        [ { C.role = "assistant"; content = [ compaction ]; marker = false } ];
      cache = Some (obj ~messages:(Some C.Latest_assistant) ());
      explicit = C.Explicit_all;
    }
  in
  check "cache compaction only noop" (C.apply compaction_only = compaction_only)

(* ---------- error-partial.test.ts (pure parts) ---------- *)

let () =
  let error =
    {
      Ai_core.reason_tag = "Provider";
      message = "Overloaded";
      partial = None;
    }
  in
  (* no output before failure: error unchanged *)
  check "partial none unchanged" (Ai_core.with_partial error None = error);
  check "partial empty fold none"
    (Ai_core.partial_of_fold (Ai_core.fold_empty ()) = None);
  (* text before failure is kept *)
  let state = Ai_core.fold_empty () in
  ignore
    (Ai_core.fold_reduce state
       (Turn.Text_delta { id = "text-0"; text = "Partial answer"; native = None }));
  let partial = Ai_core.partial_of_fold state in
  check "partial text" (partial = Some { Ai_core.text = "Partial answer" });
  let attached = Ai_core.with_partial error partial in
  check "partial attached, reason kept"
    (attached.Ai_core.reason_tag = "Provider"
     && attached.Ai_core.partial = Some { Ai_core.text = "Partial answer" });
  (* encodes/decodes its partial *)
  check "partial json roundtrip"
    (Ai_core.partial_of_json
       (Ai_core.partial_to_json { Ai_core.text = "Partial answer" })
     = Some { Ai_core.text = "Partial answer" })

let () = print_endline "test_ut_ai2 ok"
