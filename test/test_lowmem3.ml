(* models.dev refresh memory work (2026-12-19): native-int SHA-256
   body digest, curl -i head splitting without copying the body,
   and the offset-based parse of multi-block (proxy CONNECT +
   response) curl -i output. *)

open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("FAIL " ^ name) else Printf.printf "ok %s\n%!" name

let () =
  (* digest: padding boundaries (55/56/63/64/119/120) and a
     multi-block input, against sha256sum *)
  List.iter
    (fun (n, hex) ->
      check
        (Printf.sprintf "body_digest a*%d" n)
        (Free_models.body_digest (String.make n 'a') = hex))
    [
      (0, "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
      (55, "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318");
      (56, "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a");
      (63, "7d3e74a05d7db15bce4ad9ec0658ea98e3f06eeecf16b4c6fff2da457ddc2f34");
      (64, "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb");
      (119, "31eba51c313a5c08226adf18d4a359cfdfd8d2e816b13f4af952f7ea6584dcfb");
      (120, "2f3d335432c70b580af0e8e1b3674a7c020d683aa5f73aaaedfdc55af904c21c");
      (1000, "41edece42d63e8d9bf515a9ba6932e1c20cbc9f5a5d134645adb5db1b9737ea3");
    ];
  check "body_digest abc"
    (Free_models.body_digest "abc"
    = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
  (* head splitting *)
  let proxy = "HTTP/1.1 200 Connection Established\r\n\r\n" in
  let resp = "HTTP/2 200\r\netag: \"x\"\r\ncontent-type: application/json\r\n\r\n" in
  let body = "{\"a\":{\"id\":\"a\"}}\r\n\r\nHTTP/ not a head" in
  let raw = proxy ^ resp ^ body in
  (match Http_engine.final_head_end raw with
   | Some (at, start) ->
       check "final_head_end skips the proxy block"
         (String.sub raw start (String.length raw - start) = body);
       check "final_head_end head ends at the last blank line"
         (at = String.length proxy + String.length resp - 4)
   | None -> check "final_head_end found" false);
  check "final_head_end: no blank line yet" (Http_engine.final_head_end "HTTP/1.1 200 OK\r\nx: y" = None);
  check "final_head_end: cannot tell whether a block follows"
    (Http_engine.final_head_end "HTTP/1.1 200 OK\r\n\r\nHT" = None);
  check "final_head_end: head with empty body"
    (Http_engine.final_head_end "HTTP/1.1 304 Not Modified\r\n\r\n" = Some (25, 29));
  (* offset parse of the whole text *)
  (match Catalog_fetch.parse_http_response raw with
   | Some (status, headers, parsed_body) ->
       check "parse status of the last block" (status = 200);
       check "parse headers of the last block" (List.assoc_opt "etag" headers = Some "\"x\"");
       check "parse body exact" (parsed_body = body)
   | None -> check "parse_http_response" false);
  check "parse: a lone interim block parses as an empty-body response (old behavior)"
    (Catalog_fetch.parse_http_response proxy = Some (200, [], ""));
  print_endline "test_lowmem3 ok"
