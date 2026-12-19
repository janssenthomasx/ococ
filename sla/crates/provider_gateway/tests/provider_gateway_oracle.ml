(* Differential oracle for the provider_gateway crate. *)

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

let url_line tag input suffix =
  Printf.printf "%s url -> %s\n" tag
    (match Provider_gateway.gateway_url input suffix with
     | Some u -> esc u
     | None -> "-")

let text_url tag input suffix = url_line tag (Some (Json.String input)) suffix

let fp_line tag secret =
  Printf.printf "%s fp -> %s\n" tag (esc (Provider_gateway.fingerprint secret))

let () =
  text_url "U00" " https://proxy.example.com/team/v1/?x=1#top " "/v1";
  text_url "U01" "http://localhost:4000" "/v1";
  text_url "U02" "https://kong.example.com/openai/chat/completions" "/chat/completions";
  text_url "U03" "https://proxy.example.com/v1/v1" "/v1";
  text_url "U04" "proxy.example.com" "/v1";
  text_url "U05" "ftp://proxy.example.com" "/v1";
  text_url "U06" "" "/v1";
  text_url "U07" "http://" "/v1";
  text_url "U08" "https://" "";
  text_url "U09" "http://a" "";
  text_url "U10" "http://a/" "";
  text_url "U11" "http://a///" "";
  text_url "U12" "http://a/b#frag" "";
  text_url "U13" "http://a/b?query" "";
  text_url "U14" "http://a/b?" "";
  text_url "U15" "http://a/v1" "v1";
  text_url "U16" "http://a/v1" "/v1/";
  text_url "U17" "http://a/V1" "/v1";
  text_url "U18" "HTTP://a/v1" "/v1";
  text_url "U19" "\t http://a/b \n" "";
  text_url "U20" "http://a/b/v1?x=/v1" "/v1";
  text_url "U21" "https://a" "a";
  text_url "U22" "https://a" "https://a";
  text_url "U23" "http://a//v1" "/v1";
  text_url "U24" "http://a/b#" "/b";
  url_line "U25" None "/v1";
  url_line "U26" (Some (Json.Number "4000")) "/v1";
  url_line "U27" (Some (Json.Bool true)) "/v1";
  url_line "U28" (Some Json.Null) "/v1";
  fp_line "P0" (Some "sk-secret");
  fp_line "P1" None;
  fp_line "P2" (Some "");
  fp_line "P3" (Some "a");
  fp_line "P4" (Some "abc");
  fp_line "P5" (Some "The quick brown fox jumps over the lazy dog");
  fp_line "P6" (Some "\xc3\xa9")
