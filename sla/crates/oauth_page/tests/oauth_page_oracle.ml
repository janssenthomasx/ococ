(* Differential oracle for oauth_page: drives the real
   lib/oauth_page.ml over the same cases as the SLA harness. *)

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

let case_line label doc = Printf.printf "%s=%s\n" label (esc doc)

let fnv1a s =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c))) 1099511628211L)
    s;
  !h

let seg s start count =
  let c = min count (String.length s - start) in
  String.sub s start c

let doc_case label doc =
  let n = String.length doc in
  Printf.printf "%s=len:%d:h:%s:head:%s:mid:%s:tail:%s\n" label n
    (Printf.sprintf "%016Lx" (fnv1a doc))
    (esc (seg doc 0 80))
    (esc (seg doc (n / 2) 80))
    (esc (seg doc (if n > 80 then n - 80 else 0) 80))

let weird_text = "<script>&\"'\\\x01\x1f\xc3\xa9"

let () =
  case_line "esc_html" (Oauth_page.escape_html weird_text);
  case_line "esc_html_plain" (Oauth_page.escape_html "plain text 123");
  case_line "script_string" (Oauth_page.script_string weird_text);
  case_line "script_string_lt" (Oauth_page.script_string "</script><b>");
  doc_case "success_provider" (Oauth_page.success ~provider:"GitHub" ());
  doc_case "error_provider" (Oauth_page.error ~provider:"GitHub" "  padded detail \n");
  doc_case "bootstrap_provider"
    (Oauth_page.bootstrap ~token_path:"/oauth/token?x=<1>" ~provider:"Git\"Hub" ());
  doc_case "card_direct"
    (Oauth_page.render_card ~status:"pending" ~headline:"Head <line>"
       ~message:"Msg & raw" ~detail:"  d  " ~footnote:"foot 'note'" ());
  doc_case "doc_direct"
    (Oauth_page.render_document ~title:"T<itle" ~body:"<p>body</p>"
       ~script:"var x=1;" ());
