(* Differential oracle for the verbosity crate: canonical lines
   from the OCaml original (lib/verbosity.ml + lib/json.ml). *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let opt_esc = function Some s -> esc s | None -> "none"

let sup_ids =
  [
    "gpt-6"; "gpt-6.1"; "xgpt-6y"; "gpt-5"; "gpt-5.1"; "gpt-5.6"; "gpt-5.7";
    "gpt-5.0"; "gpt-5-mini"; "gpt-5-nano"; "gpt-5-mini-x"; "gpt-5-minix";
    "gpt-5-chat"; "gpt-5.2-chat"; "gpt-5-image"; "openai/gpt-5.3";
    "a.gpt-5.3"; "agpt-5.3"; "gpt-5.3:free"; "gpt-5."; "gpt-5.12"; "gpt-4";
    "claude-3"; ""; "gpt-55"; "gpt-5.6-nano"; "x/gpt-5-nano"; "gpt-6-chat";
    "GPT-5";
  ]

let ocases =
  [
    ("@opencode/ai/providers/openai", "GPT-5.2");
    ("@opencode/ai/providers/openai/responses", "gpt-5");
    ("@opencode/ai/providers/azure", "gpt-4o");
    ("@opencode/ai/providers/azure/responses", "o3");
    ("@opencode/ai/providers/amazon-bedrock/mantle/responses", "openai.gpt-5.2");
    ("@opencode/ai/providers/amazon-bedrock/mantle/responses", "gpt-5.2");
    ("@opencode/ai/providers/amazon-bedrock/mantle/responses", "OpenAI.GPT-5");
    ("@opencode/ai/providers/cloudflare-ai-gateway", "openai/gpt-5");
    ("@opencode/ai/providers/vercel-ai-gateway", "openai/gpt-5-mini");
    ("aisdk:@ai-sdk/gateway", "openai/gpt-6");
    ("aisdk:@ai-sdk/gateway", "gpt-5");
    ("@opencode/ai/providers/anthropic", "openai/gpt-5");
    ("@opencode/ai/providers/openai", "");
    ("@opencode/ai/providers/amazon-bedrock/mantle/responses", "openai.");
    ("@opencode/ai/providers/amazon-bedrock/mantle", "openai.gpt-5");
  ]

let json_opt = function
  | 0 -> None
  | 1 -> Some (Json.Object [ ("temperature", Json.Number "1") ])
  | 2 -> Some (Json.Object [ ("textVerbosity", Json.Null) ])
  | 3 -> Some (Json.Object [ ("textVerbosity", Json.String "high") ])
  | 4 -> Some (Json.Number "1")
  | _ ->
      Some
        (Json.Object
           [
             ( "nested",
               Json.Object [ ("textVerbosity", Json.String "high") ] );
           ])

let dcases =
  [
    ("@opencode/ai/providers/openai", "gpt-5.2", 0, 0, 0);
    ("@opencode/ai/providers/openai", "gpt-5.2", 2, 0, 0);
    ("@opencode/ai/providers/openai", "gpt-5.2", 3, 0, 0);
    ("@opencode/ai/providers/openai", "gpt-5.2", 0, 2, 0);
    ("@opencode/ai/providers/openai", "gpt-5.2", 0, 0, 3);
    ("@opencode/ai/providers/openai", "gpt-4", 0, 0, 0);
    ("@opencode/ai/providers/anthropic", "gpt-5.2", 0, 0, 0);
    ("aisdk:@ai-sdk/gateway", "openai/gpt-5-mini", 1, 1, 1);
    ("@opencode/ai/providers/openai", "gpt-5.2", 4, 0, 0);
    ("@opencode/ai/providers/openai", "gpt-5.2", 5, 5, 5);
    ( "@opencode/ai/providers/amazon-bedrock/mantle/responses",
      "openai.gpt-5.3", 0, 0, 0 );
    ("@opencode/ai/providers/openai", "gpt-5.7", 0, 0, 0);
    ("@opencode/ai/providers/openai", "gpt-6", 0, 0, 0);
    ("@opencode/ai/providers/openai", "gpt-5.2-chat", 0, 0, 0);
  ]

let () =
  List.iteri
    (fun k id ->
      Printf.printf "S%d id=%s sup=%d\n" k (esc id)
        (if Verbosity.supports_verbosity id then 1 else 0))
    sup_ids;
  List.iteri
    (fun k (package, model_id) ->
      Printf.printf "O%d pkg=%s mid=%s -> %s\n" k (esc package)
        (esc model_id)
        (opt_esc (Verbosity.openai_model_id ~package ~model_id)))
    ocases;
  List.iteri
    (fun k (package, model_id, o, s, v) ->
      Printf.printf "D%d pkg=%s mid=%s o=%d s=%d v=%d -> %s\n" k
        (esc package) (esc model_id) o s v
        (opt_esc
           (Verbosity.default ~package ~model_id
              ~options:(json_opt o) ~settings:(json_opt s)
              ~variant_settings:(json_opt v))))
    dcases
