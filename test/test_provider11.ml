(* Batch24 provider11: Meta runner main routing (meta / meta/responses
   / meta/messages), image detail session native feeding, provider
   error body/http retention, instruction delta notice persistence.
   Original: providers/meta.ts apis language [MetaResponses,
   OpenAIChat, MetaMessages], baseURL https://api.meta.ai/v1,
   META_API_KEY bearer; image-detail.test.ts native detail;
   error-retention.test.ts reason.body/http; instruction-state.ts
   commit + message-updater session.instructions.updated. *)

open Ocaml_opencode_lib

module RP = Runner_provider
module RR = Runner_routing

let check name condition =
  if not condition then failwith ("provider11: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let make_model ~provider_id ~id ?package () : Models_catalog.model_info =
  {
    Models_catalog.id;
    model_id = id;
    provider_id;
    canonical = None;
    type_ = "chat";
    family = None;
    name = id;
    package;
    settings = None;
    headers = None;
    body = None;
    capabilities =
      {
        Models_catalog.tools = true;
        input = [ "text"; "image" ];
        output = [ "text" ];
        temperature = None;
        reasoning_updates = None;
        tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
      };
    variants = [];
    released = 1.;
    cost = [];
    status = "active";
    enabled = true;
    limit_context = 200_000;
    limit_input = None;
    speed = None;
    promotion = None;
    limit_output = 4096;
  }

let snapshot ~id ~package ~settings models : Models_catalog.snapshot =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider id) with
        activation = Models_catalog.Auto;
        package;
        settings;
      };
    models;
    environment = [];
  }

let settings fields = Some (Json.Object fields)
let jstr value = Json.String value

let request provider_id id history : Session_runner.request =
  {
    session_id = "ses_provider11";
    agent = Agent.default_info "build";
    model = { Message.id; providerID = provider_id; variant = None };
    step = 1;
    attempt = 1;
    last_step = false;
    system = [ "system prompt" ];
    history;
  }

let prepare catalog req =
  let config =
    RP.create ~catalog ~credentials:(Credential.create_store ())
      ~getenv:(fun _ -> None) ()
  in
  match RR.prepare config req with
  | Ok (RR.Legacy (resolved, transport)) ->
      (RP.route_to_string resolved.route, transport)
  | Ok (RR.Extended (resolved, transport)) ->
      (RR.route_to_string resolved.route, transport)
  | Error error -> failwith ("prepare: " ^ error.error.message)

let image_file native =
  Message.Object
    [
      ("data", Message.String "AAAA");
      ("mime", Message.String "image/png");
      ("name", Message.String "pic.png");
      ("source", Message.Object [ ("type", Message.String "inline") ]);
      ("native", native);
    ]

let user_with files =
  Message.User
    {
      base = Message.base ();
      text = "look";
      files = Some files;
      agents = None;
      skills = None;
    }

let () =
  (* --- Meta runner main routing --- *)
  check "meta package responses"
    (RR.route_of_package "@opencode/ai/providers/meta"
     = Some RR.Meta_responses);
  check "meta/responses"
    (RR.route_of_package "@opencode/ai/providers/meta/responses"
     = Some RR.Meta_responses);
  check "meta/messages"
    (RR.route_of_package "@opencode/ai/providers/meta/messages"
     = Some RR.Meta_messages);
  check "meta/chat stays legacy chat"
    (RP.route_of_package "@opencode/ai/providers/meta/chat"
     = Some RP.Openai_chat);
  let catalog =
    [
      snapshot ~id:"meta" ~package:"@opencode/ai/providers/meta"
        ~settings:(settings [ ("apiKey", jstr "k") ])
        [ make_model ~provider_id:"meta" ~id:"muse-spark" () ];
      snapshot ~id:"meta-msg" ~package:"@opencode/ai/providers/meta/messages"
        ~settings:(settings [ ("apiKey", jstr "k") ])
        [ make_model ~provider_id:"meta-msg" ~id:"muse-spark" () ];
      snapshot ~id:"meta-chat" ~package:"@opencode/ai/providers/meta/chat"
        ~settings:(settings [ ("apiKey", jstr "k") ])
        [ make_model ~provider_id:"meta-chat" ~id:"muse-spark" () ];
    ]
  in
  let history = [ Message.user "hello" ] in
  let route, transport = prepare catalog (request "meta" "muse-spark" history) in
  check "meta responses route" (route = "meta-responses");
  check "meta responses url"
    (transport.url = "https://api.meta.ai/v1/responses");
  check "meta responses stateless store false"
    (contains transport.body "\"store\":false");
  check "meta responses include reasoning"
    (contains transport.body "reasoning.encrypted_content");
  let route, transport =
    prepare catalog (request "meta-msg" "muse-spark" history)
  in
  check "meta messages route" (route = "meta-messages");
  check "meta messages url" (transport.url = "https://api.meta.ai/v1/messages");
  check "meta messages adaptive thinking omitted"
    (contains transport.body "\"thinking\":{\"type\":\"adaptive\""
    && contains transport.body "\"display\":\"omitted\"");
  check "meta messages no anthropic-version header"
    (not
       (List.exists
          (fun (name, _) -> String.lowercase_ascii name = "anthropic-version")
          transport.headers));
  let _route, transport =
    prepare catalog (request "meta-chat" "muse-spark" history)
  in
  check "meta chat url"
    (transport.url = "https://api.meta.ai/v1/chat/completions");
  check "meta chat max_completion_tokens"
    (contains transport.body "\"max_completion_tokens\"");

  (* --- image detail session native feeding --- *)
  let native =
    Message.Object
      [ ("meta", Message.Object [ ("detail", Message.String "high") ]) ]
  in
  let history = [ user_with [ image_file native ] ] in
  let _route, transport = prepare catalog (request "meta" "muse-spark" history) in
  check "session native detail reaches meta responses"
    (contains transport.body "\"detail\":\"high\"");
  let native_openai =
    Message.Object
      [ ("openai", Message.Object [ ("detail", Message.String "low") ]) ]
  in
  let history = [ user_with [ image_file native_openai ] ] in
  let _route, transport =
    prepare catalog (request "meta-chat" "muse-spark" history)
  in
  check "chat lowering ignores detail as original"
    (contains transport.body "\"image_url\""
    && not (contains transport.body "\"detail\""));
  (* attachment layer carries native verbatim *)
  (match
     Media_lowering.attachments_of_files (Some [ image_file native ])
   with
   | [ attachment ] ->
       check "attachment native retained" (attachment.native = Some native)
   | _ -> failwith "attachment shape");

  (* --- error retention body/http --- *)
  let body =
    "{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"Slow \
     down\",\"details\":{\"opaque\":[1,2]}},\"trace\":{\"opaque\":\"outer\"}}"
  in
  let classified =
    Provider_openai.classify ~message:"Slow down" ~status:200
      ~code:"rate_limit_exceeded" ~raw_body:body
      ~url:"https://provider.test/responses"
      ~headers:[ ("x-provider-trace", "trace-1") ] ()
  in
  check "classify retains body" (classified.body = Some body);
  check "classify retains http"
    (match classified.http with
     | Some http ->
         http.status = 200 && http.url = "https://provider.test/responses"
         && List.assoc_opt "x-provider-trace" http.headers = Some "trace-1"
     | None -> false);
  let transport_error =
    Provider_transport.error_of_response ~url:"https://provider.test/v1"
      ~status:429 ~headers:[ ("x-provider-trace", "trace-1") ] body
  in
  check "transport retains body/url"
    (transport_error.body = Some body
    && (match transport_error.http with Some h -> h.url = "https://provider.test/v1" | None -> false));
  let session_error = RP.error_of_transport transport_error in
  check "session provider_error retains body/http"
    (session_error.body = Some body
    && match session_error.http with
       | Some http -> http.status = 429
       | None -> false);
  let routed = RR.error_of_provider classified in
  check "routing error retains body/http"
    (routed.body = Some body && routed.http <> None);
  let of_provider = Provider_transport.of_provider_error classified in
  check "of_provider_error retains body/url/headers"
    (of_provider.body = Some body
    && (match of_provider.http with Some h -> h.url = "https://provider.test/responses" | None -> false)
    && List.assoc_opt "x-provider-trace" of_provider.headers
       = Some "trace-1");

  (* --- instruction delta notice shape --- *)
  let notice =
    Message.system
      ~metadata:
        [
          ("notice", Message.String "instructions");
          ( "instructionSources",
            Message.Array [ Message.String "core/codemode" ] );
          ( "instructionDelta",
            Message.Object
              [ ("core/codemode", Message.String "abc123") ] );
        ]
      ~description:"Instructions updated: core/codemode" "catalog changed"
  in
  (match (Message.base_of notice).metadata with
   | Some metadata ->
       check "notice metadata"
         (List.assoc_opt "notice" metadata
          = Some (Message.String "instructions")
         && List.assoc_opt "instructionDelta" metadata <> None)
   | None -> failwith "notice metadata missing");
  check "notice description"
    (match notice with
     | Message.System { description; _ } ->
         description = Some "Instructions updated: core/codemode"
     | _ -> false);
  print_endline "test_provider11 ok"
