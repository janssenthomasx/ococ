open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let hex text =
  let buf = Buffer.create (String.length text * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    text;
  Buffer.contents buf

let bytes_of_hex text =
  let digit = function
    | '0' .. '9' as c -> Char.code c - Char.code '0'
    | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
    | _ -> failwith "hex"
  in
  String.init
    (String.length text / 2)
    (fun i -> Char.chr ((digit text.[2 * i] * 16) + digit text.[(2 * i) + 1]))

let () =
  (* 1. uname(2) stub, no fork *)
  check "uname sysname" (Shell_select.uname_field 0 <> "");
  check "uname machine" (Shell_select.uname_field 1 <> "");
  check "uname release" (Shell_select.uname_field 2 <> "");
  check "uname bad field" (Shell_select.uname_field 99 = "");
  check "platform linux"
    (Shell_select.uname_field 0 <> "Linux"
    || Shell_select.platform = Shell_select.Unix);

  (* 2. default_tools lazy, shared *)
  let tools = Lazy.force Runner_provider.default_tools in
  check "default tools nonempty" (tools <> []);
  check "default tools shared"
    (Lazy.force Runner_provider.default_tools == tools);

  (* 3. completions on demand, byte shape + alias identity *)
  let bash = Option.get (Completions.script "bash") in
  check "bash script" (String.length bash > 10000);
  check "sh alias" (Completions.script "sh" = Some bash);
  check "zsh script"
    (String.length (Option.get (Completions.script "zsh")) > 1000);
  check "fish script"
    (String.length (Option.get (Completions.script "fish")) > 1000);
  check "powershell script"
    (String.length (Option.get (Completions.script "powershell")) > 1000);
  check "pwsh alias"
    (Completions.script "pwsh" = Completions.script "powershell");
  check "unknown shell" (Completions.script "tcsh" = None);

  (* 4/5. json parser boundary semantics *)
  let parse s = Json.parse_exn s in
  check "unicode escape"
    (parse {|"Aé\ud83d\ude00"|} = Json.String "A\xc3\xa9\xf0\x9f\x98\x80");
  check "lone surrogate"
    (parse {|"\ud800x"|} = Json.String "\xef\xbf\xbdx");
  check "lone low surrogate"
    (parse {|"\udc00"|} = Json.String "\xef\xbf\xbd");
  check "escapes"
    (parse {|"a\nb\t\"c\\d\/e"|} = Json.String "a\nb\t\"c\\d/e");
  check "long plain string"
    (parse ("\"" ^ String.make 5000 'x' ^ "\"")
    = Json.String (String.make 5000 'x'));
  check "dedup first position last value"
    (Json.to_string (parse {|{"a":1,"b":2,"a":3}|}) = {|{"a":3,"b":2}|});
  check "dedup many fields"
    (Json.find "k40"
       (parse
          ("{"
          ^ String.concat ","
              (List.init 41 (fun i -> Printf.sprintf {|"k%d":%d|} i i))
          ^ {|,"k40":99}|}))
    = Some (Json.Number "99"));
  check "find missing" (Json.find "nope" (parse {|{"a":1}|}) = None);
  check "numbers"
    (Json.to_string (parse "[-0,1.5e+10,2E-3,0]") = "[-0,1.5e+10,2E-3,0]");
  check "trailing comma array" (Json.to_string (parse "[1,2,]") = "[1,2]");
  check "trailing comma object"
    (Json.to_string (parse {|{"a":1,}|}) = {|{"a":1}|});
  check "comments and bom"
    (Json.to_string (parse "\xef\xbb\xbf// hi\n{\"a\":/*x*/1}") = {|{"a":1}|});
  let fails s =
    match Json.parse s with Error _ -> true | Ok _ -> false
  in
  List.iter
    (fun s -> check ("reject " ^ s) (fails s))
    [
      ""; "{"; "["; "\"unterminated"; "\"bad\\q\""; "\"bad\\u12xz\"";
      "[1 2]"; "{\"a\" 1}"; "{\"a\":}"; "tru"; "01"; "-"; "1."; "1e";
      "1e+"; "\"\001\""; "[1,"; "{\"a\":1"; "/* unterminated";
    ];

  (* 6. apply_date_costs: first matching override wins *)
  let catalog =
    Models_catalog.decode_catalog ~today:"2026-06-01"
      (Json.parse_exn
         {|{"acme":{"id":"acme","name":"Acme","env":["ACME_KEY"],
            "models":{"m1":{"id":"m1","type":"chat","name":"M1",
              "release_date":"2026-01-01",
              "modalities":{"input":["text"],"output":["text"]},
              "capabilities":{"tools":{"supported":true},
                              "reasoning":{"supported":false}},
              "limit":{"context":1000,"output":100},
              "cost":{"text":{"input":{"price":10},"output":{"price":30}}},
              "api":{"chat":{"base_url":"https://example.invalid/v1",
                "sdk":{"aisdk":"@ai-sdk/openai-compatible"}}}}}}}|})
  in
  let cost input : Models_catalog.cost list =
    [
      {
        tier_size = None;
        input;
        output = 0.;
        cache_read = 0.;
        cache_write = 0.;
      };
    ]
  in
  let override input : Models_catalog.date_cost =
    {
      provider_id = "acme";
      model_id = "m1";
      cases =
        [ { date = None; case_cost = cost input; case_promotion = None } ];
    }
  in
  let applied =
    Models_catalog.apply_date_costs ~today:"2026-06-01" catalog
      [ override 111.; override 222. ]
  in
  (match applied with
  | [ snapshot ] -> (
      match snapshot.models with
      | [ model ] ->
          check "first override wins" ((List.hd model.cost).input = 111.)
      | _ -> failwith "models")
  | _ -> failwith "catalog");

  (* 7. provider packages index *)
  check "package get"
    (match Provider_packages.get "@opencode/ai/providers/anthropic" with
    | Some spec -> spec.provider = "anthropic"
    | None -> false);
  check "package alias"
    (Provider_packages.get
       "@opencode/ai/providers/openai-compatible-responses"
    = Provider_packages.get
        "@opencode/ai/providers/openai-compatible/responses");
  check "package mem_all"
    (Provider_packages.mem_all "@opencode/ai/providers/anthropic"
    && Provider_packages.mem_all
         "@opencode/ai/providers/openai-compatible-responses"
    && not (Provider_packages.mem_all "@opencode/ai/providers/nope"));

  (* 8. base64: exact old line-trim semantics *)
  let dec = Catalog_fetch.base64_decode in
  check "b64 plain" (dec "aGVsbG8=" = Some "hello");
  check "b64 no padding needed" (dec "aGVsbG8h" = Some "hello!");
  check "b64 double pad" (dec "aGk=" = Some "hi");
  check "b64 line trim"
    (dec "  aGVs\n\tbG8=\r\n" = Some "hello");
  check "b64 formfeed edge trim" (dec "\012aGVsbG8=\012" = Some "hello");
  check "b64 internal space rejected" (dec "aGVs bG8=" = None);
  check "b64 internal tab rejected" (dec "aGVs\tbG8=" = None);
  check "b64 bad length" (dec "aGVsbG8" = None);
  check "b64 bad char" (dec "aGVsbG8*" = None);
  check "b64 empty" (dec "" = Some "");
  check "b64 roundtrip"
    (dec (Catalog_fetch.base64_encode "hello?") = Some "hello?");

  (* 9. AES lazy sbox known vectors *)
  let key256 = bytes_of_hex "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f" in
  let block = bytes_of_hex "00112233445566778899aabbccddeeff" in
  check "aes256 vector"
    (hex
       (Machine_link.aes256_encrypt_block
          (Machine_link.aes256_round_keys key256)
          block)
    = "8ea2b7ca516745bfeafc49904b496089");
  let key128 = bytes_of_hex "000102030405060708090a0b0c0d0e0f" in
  check "aes128 vector"
    (hex (Media_lowering.Pdf.aes128_encrypt_block key128 block)
    = "69c4e0d86a7b0430d8cdb78070b4c55a");

  print_endline "test_perfcheck ok"
