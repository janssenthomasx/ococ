open Ocaml_opencode_lib

module T = Provider_transport

let check name condition =
  if not condition then failwith ("free_diff: " ^ name)

let is_hex s =
  String.length s > 0
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       s

(* Trace headers match the original Effect HttpClient shape:
   b3 = trace-span-1-parent, traceparent = 00-trace-span-01,
   sharing trace and span ids. *)
let () =
  let headers = T.trace_headers () in
  let b3 = List.assoc "b3" headers in
  let traceparent = List.assoc "traceparent" headers in
  (match String.split_on_char '-' b3 with
   | [ trace; span; "1"; parent ] ->
       check "b3 trace hex" (String.length trace = 32 && is_hex trace);
       check "b3 span hex" (String.length span = 16 && is_hex span);
       check "b3 parent hex" (String.length parent = 16 && is_hex parent);
       check "traceparent shares ids"
         (traceparent = "00-" ^ trace ^ "-" ^ span ^ "-01")
   | _ -> check "b3 shape" false);
  (* Fetch-host meta line: url/method/headers JSON, framing headers
     dropped, values escaped. *)
  let request =
    T.make_request ~url:"https://opencode.ai/inference/openai/v1/responses"
      ~body:"{}" ()
  in
  let meta =
    T.fetch_meta request
      [
        ("authorization", "Bearer public");
        ("content-length", "2");
        ("expect", "");
        ("x-test", "a\"b\\c");
      ]
  in
  check "meta newline terminated"
    (String.length meta > 0 && meta.[String.length meta - 1] = '\n');
  check "meta url"
    (Provider_openai.contains_ci meta "inference/openai/v1/responses");
  check "meta drops content-length"
    (not (Provider_openai.contains_ci meta "content-length"));
  check "meta escapes quotes" (Provider_openai.contains_ci meta "a\\\"b");
  (* request_headers injects trace headers once. *)
  (match T.request_headers request with
   | Ok headers ->
       check "request_headers b3" (List.mem_assoc "b3" headers);
       check "request_headers traceparent"
         (List.mem_assoc "traceparent" headers)
   | Error _ -> check "request_headers ok" false);
  print_endline "test_free_diff ok"
