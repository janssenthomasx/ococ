(* Differential oracle for codemode_fetch: drives the real
   lib/codemode_fetch.ml over the same cases as the SLA harness. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bool_s b = if b then "true" else "false"

let opt_s = function
  | Some s -> "Some(" ^ esc s ^ ")"
  | None -> "None"

let res_s = function
  | Ok s -> "Ok(" ^ esc s ^ ")"
  | Error e -> "Error(" ^ esc e ^ ")"

let line2 label value = Printf.printf "%s=%s\n" label value

let init_method m = Json.Object [ ("method", m) ]

let mixed_array =
  Json.Array
    [
      Json.String "a";
      Json.Number "1";
      Json.Null;
      Json.Bool true;
      Json.Object [];
      Json.Array [];
    ]

let idem_case label args = line2 label (bool_s (Codemode_fetch.idempotent args))

let disp_case label args =
  let method_, url = Codemode_fetch.display args in
  Printf.printf "%s=%s|%s\n" label (esc method_) (esc url)

let url_case label url =
  Printf.printf "%s=%s|scheme=%s|cred=%s|init=%s|redir=%s|origin=%s\n" label
    (esc (Codemode_fetch.strip_fragment url))
    (opt_s (Codemode_fetch.scheme_of url))
    (bool_s (Codemode_fetch.has_credentials url))
    (res_s (Codemode_fetch.validate_initial url))
    (res_s (Codemode_fetch.validate_redirect ~from:"http://from.example/" url))
    (esc (Codemode_fetch.origin_of url))

let redir_method_case label status method_ =
  let m, drop = Codemode_fetch.redirected_method ~status ~method_ in
  Printf.printf "%s=%s|drop=%s\n" label (esc m) (bool_s drop)

let headers_dump hs =
  "["
  ^ String.concat ","
      (List.map (fun (n, v) -> esc n ^ ":" ^ esc v) hs)
  ^ "]"

let headers_case label directory path hs =
  line2 label
    (headers_dump (Codemode_fetch.opencode_headers ~directory ~path hs))

let () =
  line2 "timeout_ms" (string_of_int Codemode_fetch.timeout_ms);
  line2 "max_redirects" (string_of_int Codemode_fetch.max_redirects);
  line2 "is_redirect_301" (bool_s (Codemode_fetch.is_redirect_status 301));
  line2 "is_redirect_304" (bool_s (Codemode_fetch.is_redirect_status 304));
  line2 "is_redirect_308" (bool_s (Codemode_fetch.is_redirect_status 308));
  line2 "is_record_obj" (bool_s (Codemode_fetch.is_record (Json.Object [])));
  line2 "is_record_arr" (bool_s (Codemode_fetch.is_record mixed_array));
  line2 "is_record_null" (bool_s (Codemode_fetch.is_record Json.Null));
  idem_case "idem_empty" [];
  idem_case "idem_input_only" [ Json.String "http://x/" ];
  idem_case "idem_init_empty" [ Json.String "http://x/"; Json.Object [] ];
  idem_case "idem_get" [ Json.String "http://x/"; init_method (Json.String "get") ];
  idem_case "idem_head" [ Json.String "http://x/"; init_method (Json.String "HEAD") ];
  idem_case "idem_post" [ Json.String "http://x/"; init_method (Json.String "POST") ];
  idem_case "idem_space_head" [ Json.String "http://x/"; init_method (Json.String " head") ];
  idem_case "idem_method_num" [ Json.String "http://x/"; init_method (Json.Number "3") ];
  idem_case "idem_method_null" [ Json.String "http://x/"; init_method Json.Null ];
  idem_case "idem_init_string" [ Json.String "http://x/"; Json.String "POST" ];
  idem_case "idem_three_args"
    [ Json.String "http://x/"; init_method (Json.String "DELETE"); Json.String "z" ];
  disp_case "disp_empty" [];
  disp_case "disp_url" [ Json.String "http://x/y" ];
  disp_case "disp_post" [ Json.String "http://x/y"; init_method (Json.String "post") ];
  disp_case "disp_method_num" [ Json.String "http://x/y"; init_method (Json.Number "3") ];
  disp_case "disp_method_bool" [ Json.String "http://x/y"; init_method (Json.Bool true) ];
  disp_case "disp_method_null" [ Json.String "http://x/y"; init_method Json.Null ];
  disp_case "disp_method_array" [ Json.String "http://x/y"; init_method mixed_array ];
  disp_case "disp_method_obj" [ Json.String "http://x/y"; init_method (Json.Object []) ];
  disp_case "disp_input_num" [ Json.Number "42" ];
  disp_case "disp_input_array" [ mixed_array ];
  disp_case "disp_input_obj" [ Json.Object [] ];
  disp_case "disp_init_string" [ Json.String "http://x/y"; Json.String "POST" ];
  disp_case "disp_init_no_method"
    [ Json.String "http://x/y"; Json.Object [ ("body", Json.String "b") ] ];
  url_case "url_file" "file:///etc/passwd";
  url_case "url_file_upper" "FILE://host/x";
  url_case "url_creds" "http://user:pass@host/x";
  url_case "url_frag" "https://host/x#frag";
  url_case "url_opencode" "opencode://api/path";
  url_case "url_colon_first" "://x";
  url_case "url_no_slashes_at" "a:b@c";
  url_case "url_multi_at" "http://host@evil@x/";
  url_case "url_ftp" "ftp://host/x";
  url_case "url_no_scheme" "example.com/x";
  url_case "url_plain_http" "HTTP://H.Example/X#f";
  url_case "url_empty" "";
  url_case "url_fragment_only" "#x";
  url_case "url_at_path" "http://host/p@th";
  url_case "url_userinfo_port" "https://u:p@h:8443/a?b=c#d";
  redir_method_case "rm_303_post" 303 "POST";
  redir_method_case "rm_303_head" 303 "head";
  redir_method_case "rm_303_get" 303 "GET";
  redir_method_case "rm_301_post" 301 "post";
  redir_method_case "rm_302_put" 302 "PUT";
  redir_method_case "rm_307_post" 307 "POST";
  redir_method_case "rm_308_delete" 308 "delete";
  line2 "enc_path" (esc (Codemode_fetch.encode_uri_component "/home/u/My Docs"));
  line2 "enc_utf8" (esc (Codemode_fetch.encode_uri_component "caf\xc3\xa9"));
  line2 "enc_marks" (esc (Codemode_fetch.encode_uri_component "!~*'()"));
  line2 "enc_pct_plus" (esc (Codemode_fetch.encode_uri_component "100%+x"));
  line2 "enc_empty" (esc (Codemode_fetch.encode_uri_component ""));
  headers_case "hdr_empty" "/work dir" "/api/x" [];
  headers_case "hdr_dup_case" "/w" "/api/x"
    [ ("X-Test", "1"); ("Accept", "a"); ("x-test", "2") ];
  headers_case "hdr_has_dir" "/w" "/api/x"
    [ ("X-OpenCode-Directory", "/preset") ];
  headers_case "hdr_path_carries" "/w" "/api/x?location[directory]=/z" [];
  headers_case "hdr_order" "/w" "/api/x"
    [ ("B", "1"); ("A", "2"); ("b", "3"); ("C", "4"); ("a", "5") ]
