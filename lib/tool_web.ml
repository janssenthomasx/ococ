(* The [webfetch] and [websearch] tools, mirroring opencode's built-ins.
   Source evidence: packages/core/src/tool/plugin/{webfetch,websearch}.ts,
   packages/core/src/tool/{html-markdown,http-body}.ts,
   packages/core/src/{mime,websearch}.ts and
   packages/schema/src/websearch.ts in the original tree.

   Webfetch delegates HTTP to Http_engine (sqrequest, curl
   fallback) with redirects
   disabled, so every redirect target is permission-checked before it is
   requested, exactly as the original follows redirects manually.
   Websearch delegates the provider query to an injected callback: the
   provider registry, selection persistence and consent form live in the
   host, as in the original service split. *)

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
  metadata : (string * string) list;
  (* The assert metadata as JSON when a value is not a string
     (webfetch timeout is a number); [None] serializes [metadata]
     as strings. *)
  metadata_json : Json.t option;
}

(* ---------- small string helpers ---------- *)

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with s suffix =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let contains_sub s needle =
  let n = String.length needle and len = String.length s in
  let rec go i =
    if i + n > len then false
    else if String.sub s i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let find_sub_from s needle start =
  let n = String.length needle and len = String.length s in
  let rec go i =
    if i + n > len then None
    else if String.sub s i n = needle then Some i
    else go (i + 1)
  in
  go (max 0 start)

let trim = String.trim

let split_once s sep =
  match find_sub_from s sep 0 with
  | None -> None
  | Some i ->
      Some
        ( String.sub s 0 i,
          String.sub s (i + String.length sep)
            (String.length s - i - String.length sep) )

(* ---------- HTML entities / text ---------- *)

let utf8_of_codepoint cp =
  let buf = Buffer.create 4 in
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else begin
    Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end;
  Buffer.contents buf

let named_entity = function
  | "amp" -> Some "&"
  | "lt" -> Some "<"
  | "gt" -> Some ">"
  | "quot" -> Some "\""
  | "apos" -> Some "'"
  | "nbsp" -> Some "\xc2\xa0"
  | "copy" -> Some "\xc2\xa9"
  | "reg" -> Some "\xc2\xae"
  | "trade" -> Some "\xe2\x84\xa2"
  | "hellip" -> Some "\xe2\x80\xa6"
  | "mdash" -> Some "\xe2\x80\x94"
  | "ndash" -> Some "\xe2\x80\x93"
  | "lsquo" -> Some "\xe2\x80\x98"
  | "rsquo" -> Some "\xe2\x80\x99"
  | "ldquo" -> Some "\xe2\x80\x9c"
  | "rdquo" -> Some "\xe2\x80\x9d"
  | "laquo" -> Some "\xc2\xab"
  | "raquo" -> Some "\xc2\xbb"
  | "eacute" -> Some "\xc3\xa9"
  | "egrave" -> Some "\xc3\xa8"
  | "agrave" -> Some "\xc3\xa0"
  | "ccedil" -> Some "\xc3\xa7"
  | "uuml" -> Some "\xc3\xbc"
  | "ouml" -> Some "\xc3\xb6"
  | "auml" -> Some "\xc3\xa4"
  | "szlig" -> Some "\xc3\x9f"
  | "iexcl" -> Some (utf8_of_codepoint 161)
  | "cent" -> Some (utf8_of_codepoint 162)
  | "pound" -> Some (utf8_of_codepoint 163)
  | "curren" -> Some (utf8_of_codepoint 164)
  | "yen" -> Some (utf8_of_codepoint 165)
  | "brvbar" -> Some (utf8_of_codepoint 166)
  | "sect" -> Some (utf8_of_codepoint 167)
  | "uml" -> Some (utf8_of_codepoint 168)
  | "ordf" -> Some (utf8_of_codepoint 170)
  | "not" -> Some (utf8_of_codepoint 172)
  | "shy" -> Some (utf8_of_codepoint 173)
  | "macr" -> Some (utf8_of_codepoint 175)
  | "deg" -> Some (utf8_of_codepoint 177)
  | "plusmn" -> Some (utf8_of_codepoint 178)
  | "sup2" -> Some (utf8_of_codepoint 179)
  | "sup3" -> Some (utf8_of_codepoint 180)
  | "acute" -> Some (utf8_of_codepoint 181)
  | "micro" -> Some (utf8_of_codepoint 182)
  | "para" -> Some (utf8_of_codepoint 183)
  | "middot" -> Some (utf8_of_codepoint 184)
  | "cedil" -> Some (utf8_of_codepoint 185)
  | "sup1" -> Some (utf8_of_codepoint 186)
  | "ordm" -> Some (utf8_of_codepoint 187)
  | "frac14" -> Some (utf8_of_codepoint 188)
  | "frac12" -> Some (utf8_of_codepoint 189)
  | "frac34" -> Some (utf8_of_codepoint 190)
  | "iquest" -> Some (utf8_of_codepoint 191)
  | "Agrave" -> Some (utf8_of_codepoint 192)
  | "Aacute" -> Some (utf8_of_codepoint 193)
  | "Acirc" -> Some (utf8_of_codepoint 194)
  | "Atilde" -> Some (utf8_of_codepoint 195)
  | "Auml" -> Some (utf8_of_codepoint 196)
  | "Aring" -> Some (utf8_of_codepoint 197)
  | "AElig" -> Some (utf8_of_codepoint 198)
  | "Ccedil" -> Some (utf8_of_codepoint 199)
  | "Egrave" -> Some (utf8_of_codepoint 200)
  | "Eacute" -> Some (utf8_of_codepoint 201)
  | "Ecirc" -> Some (utf8_of_codepoint 202)
  | "Euml" -> Some (utf8_of_codepoint 203)
  | "Igrave" -> Some (utf8_of_codepoint 204)
  | "Iacute" -> Some (utf8_of_codepoint 205)
  | "Icirc" -> Some (utf8_of_codepoint 206)
  | "Iuml" -> Some (utf8_of_codepoint 207)
  | "ETH" -> Some (utf8_of_codepoint 208)
  | "Ntilde" -> Some (utf8_of_codepoint 209)
  | "Ograve" -> Some (utf8_of_codepoint 210)
  | "Oacute" -> Some (utf8_of_codepoint 211)
  | "Ocirc" -> Some (utf8_of_codepoint 212)
  | "Otilde" -> Some (utf8_of_codepoint 213)
  | "Ouml" -> Some (utf8_of_codepoint 214)
  | "Oslash" -> Some (utf8_of_codepoint 216)
  | "Ugrave" -> Some (utf8_of_codepoint 217)
  | "Uacute" -> Some (utf8_of_codepoint 218)
  | "Ucirc" -> Some (utf8_of_codepoint 219)
  | "Uuml" -> Some (utf8_of_codepoint 220)
  | "Yacute" -> Some (utf8_of_codepoint 221)
  | "THORN" -> Some (utf8_of_codepoint 222)
  | "aacute" -> Some (utf8_of_codepoint 225)
  | "acirc" -> Some (utf8_of_codepoint 226)
  | "atilde" -> Some (utf8_of_codepoint 227)
  | "aring" -> Some (utf8_of_codepoint 229)
  | "aelig" -> Some (utf8_of_codepoint 230)
  | "ecirc" -> Some (utf8_of_codepoint 234)
  | "euml" -> Some (utf8_of_codepoint 235)
  | "igrave" -> Some (utf8_of_codepoint 236)
  | "iacute" -> Some (utf8_of_codepoint 237)
  | "icirc" -> Some (utf8_of_codepoint 238)
  | "iuml" -> Some (utf8_of_codepoint 239)
  | "eth" -> Some (utf8_of_codepoint 240)
  | "ntilde" -> Some (utf8_of_codepoint 241)
  | "ograve" -> Some (utf8_of_codepoint 242)
  | "oacute" -> Some (utf8_of_codepoint 243)
  | "ocirc" -> Some (utf8_of_codepoint 244)
  | "otilde" -> Some (utf8_of_codepoint 245)
  | "oslash" -> Some (utf8_of_codepoint 248)
  | "ugrave" -> Some (utf8_of_codepoint 249)
  | "uacute" -> Some (utf8_of_codepoint 250)
  | "ucirc" -> Some (utf8_of_codepoint 251)
  | "yacute" -> Some (utf8_of_codepoint 253)
  | "thorn" -> Some (utf8_of_codepoint 254)
  | "yuml" -> Some (utf8_of_codepoint 255)
  | "OElig" -> Some (utf8_of_codepoint 338)
  | "oelig" -> Some (utf8_of_codepoint 339)
  | "Scaron" -> Some (utf8_of_codepoint 352)
  | "scaron" -> Some (utf8_of_codepoint 353)
  | "Yuml" -> Some (utf8_of_codepoint 376)
  | "fnof" -> Some (utf8_of_codepoint 402)
  | "circ" -> Some (utf8_of_codepoint 710)
  | "tilde" -> Some (utf8_of_codepoint 732)
  | "Alpha" -> Some (utf8_of_codepoint 913)
  | "Beta" -> Some (utf8_of_codepoint 914)
  | "Gamma" -> Some (utf8_of_codepoint 915)
  | "Delta" -> Some (utf8_of_codepoint 916)
  | "Epsilon" -> Some (utf8_of_codepoint 917)
  | "Zeta" -> Some (utf8_of_codepoint 918)
  | "Eta" -> Some (utf8_of_codepoint 919)
  | "Theta" -> Some (utf8_of_codepoint 920)
  | "Iota" -> Some (utf8_of_codepoint 921)
  | "Kappa" -> Some (utf8_of_codepoint 922)
  | "Lambda" -> Some (utf8_of_codepoint 923)
  | "Mu" -> Some (utf8_of_codepoint 924)
  | "Nu" -> Some (utf8_of_codepoint 925)
  | "Xi" -> Some (utf8_of_codepoint 926)
  | "Omicron" -> Some (utf8_of_codepoint 927)
  | "Pi" -> Some (utf8_of_codepoint 928)
  | "Rho" -> Some (utf8_of_codepoint 929)
  | "Sigma" -> Some (utf8_of_codepoint 931)
  | "Tau" -> Some (utf8_of_codepoint 932)
  | "Upsilon" -> Some (utf8_of_codepoint 933)
  | "Phi" -> Some (utf8_of_codepoint 934)
  | "Chi" -> Some (utf8_of_codepoint 935)
  | "Psi" -> Some (utf8_of_codepoint 936)
  | "Omega" -> Some (utf8_of_codepoint 937)
  | "alpha" -> Some (utf8_of_codepoint 945)
  | "beta" -> Some (utf8_of_codepoint 946)
  | "gamma" -> Some (utf8_of_codepoint 947)
  | "delta" -> Some (utf8_of_codepoint 948)
  | "epsilon" -> Some (utf8_of_codepoint 949)
  | "zeta" -> Some (utf8_of_codepoint 950)
  | "eta" -> Some (utf8_of_codepoint 951)
  | "theta" -> Some (utf8_of_codepoint 952)
  | "iota" -> Some (utf8_of_codepoint 953)
  | "kappa" -> Some (utf8_of_codepoint 954)
  | "lambda" -> Some (utf8_of_codepoint 955)
  | "mu" -> Some (utf8_of_codepoint 956)
  | "nu" -> Some (utf8_of_codepoint 957)
  | "xi" -> Some (utf8_of_codepoint 958)
  | "omicron" -> Some (utf8_of_codepoint 959)
  | "pi" -> Some (utf8_of_codepoint 960)
  | "rho" -> Some (utf8_of_codepoint 961)
  | "sigmaf" -> Some (utf8_of_codepoint 962)
  | "sigma" -> Some (utf8_of_codepoint 963)
  | "tau" -> Some (utf8_of_codepoint 964)
  | "upsilon" -> Some (utf8_of_codepoint 965)
  | "phi" -> Some (utf8_of_codepoint 966)
  | "chi" -> Some (utf8_of_codepoint 967)
  | "psi" -> Some (utf8_of_codepoint 968)
  | "omega" -> Some (utf8_of_codepoint 969)
  | "thetasym" -> Some (utf8_of_codepoint 977)
  | "upsih" -> Some (utf8_of_codepoint 978)
  | "piv" -> Some (utf8_of_codepoint 982)
  | "ensp" -> Some (utf8_of_codepoint 8194)
  | "emsp" -> Some (utf8_of_codepoint 8195)
  | "thinsp" -> Some (utf8_of_codepoint 8201)
  | "zwnj" -> Some (utf8_of_codepoint 8204)
  | "zwj" -> Some (utf8_of_codepoint 8205)
  | "lrm" -> Some (utf8_of_codepoint 8206)
  | "rlm" -> Some (utf8_of_codepoint 8207)
  | "sbquo" -> Some (utf8_of_codepoint 8218)
  | "bdquo" -> Some (utf8_of_codepoint 8222)
  | "dagger" -> Some (utf8_of_codepoint 8224)
  | "Dagger" -> Some (utf8_of_codepoint 8225)
  | "bull" -> Some (utf8_of_codepoint 8226)
  | "permil" -> Some (utf8_of_codepoint 8240)
  | "prime" -> Some (utf8_of_codepoint 8242)
  | "Prime" -> Some (utf8_of_codepoint 8243)
  | "oline" -> Some (utf8_of_codepoint 8254)
  | "frasl" -> Some (utf8_of_codepoint 8260)
  | "euro" -> Some (utf8_of_codepoint 8364)
  | "image" -> Some (utf8_of_codepoint 8465)
  | "weierp" -> Some (utf8_of_codepoint 8472)
  | "real" -> Some (utf8_of_codepoint 8476)
  | "alefsym" -> Some (utf8_of_codepoint 8501)
  | "larr" -> Some (utf8_of_codepoint 8592)
  | "uarr" -> Some (utf8_of_codepoint 8593)
  | "rarr" -> Some (utf8_of_codepoint 8594)
  | "darr" -> Some (utf8_of_codepoint 8595)
  | "harr" -> Some (utf8_of_codepoint 8596)
  | "crarr" -> Some (utf8_of_codepoint 8629)
  | "lArr" -> Some (utf8_of_codepoint 8656)
  | "uArr" -> Some (utf8_of_codepoint 8657)
  | "rArr" -> Some (utf8_of_codepoint 8658)
  | "dArr" -> Some (utf8_of_codepoint 8659)
  | "hArr" -> Some (utf8_of_codepoint 8660)
  | "forall" -> Some (utf8_of_codepoint 8704)
  | "exist" -> Some (utf8_of_codepoint 8707)
  | "empty" -> Some (utf8_of_codepoint 8709)
  | "nabla" -> Some (utf8_of_codepoint 8711)
  | "isin" -> Some (utf8_of_codepoint 8712)
  | "notin" -> Some (utf8_of_codepoint 8713)
  | "ni" -> Some (utf8_of_codepoint 8715)
  | "prod" -> Some (utf8_of_codepoint 8719)
  | "sum" -> Some (utf8_of_codepoint 8721)
  | "minus" -> Some (utf8_of_codepoint 8722)
  | "lowast" -> Some (utf8_of_codepoint 8727)
  | "radic" -> Some (utf8_of_codepoint 8730)
  | "prop" -> Some (utf8_of_codepoint 8733)
  | "infin" -> Some (utf8_of_codepoint 8734)
  | "ang" -> Some (utf8_of_codepoint 8736)
  | "and" -> Some (utf8_of_codepoint 8743)
  | "or" -> Some (utf8_of_codepoint 8744)
  | "cap" -> Some (utf8_of_codepoint 8745)
  | "cup" -> Some (utf8_of_codepoint 8746)
  | "int" -> Some (utf8_of_codepoint 8747)
  | "there4" -> Some (utf8_of_codepoint 8756)
  | "sim" -> Some (utf8_of_codepoint 8764)
  | "cong" -> Some (utf8_of_codepoint 8773)
  | "asymp" -> Some (utf8_of_codepoint 8776)
  | "ne" -> Some (utf8_of_codepoint 8800)
  | "equiv" -> Some (utf8_of_codepoint 8801)
  | "le" -> Some (utf8_of_codepoint 8804)
  | "ge" -> Some (utf8_of_codepoint 8805)
  | "sub" -> Some (utf8_of_codepoint 8834)
  | "sup" -> Some (utf8_of_codepoint 8835)
  | "nsub" -> Some (utf8_of_codepoint 8836)
  | "sube" -> Some (utf8_of_codepoint 8838)
  | "supe" -> Some (utf8_of_codepoint 8839)
  | "oplus" -> Some (utf8_of_codepoint 8853)
  | "otimes" -> Some (utf8_of_codepoint 8855)
  | "perp" -> Some (utf8_of_codepoint 8869)
  | "sdot" -> Some (utf8_of_codepoint 8901)
  | "lceil" -> Some (utf8_of_codepoint 8968)
  | "rceil" -> Some (utf8_of_codepoint 8969)
  | "lfloor" -> Some (utf8_of_codepoint 8970)
  | "rfloor" -> Some (utf8_of_codepoint 8971)
  | "lang" -> Some (utf8_of_codepoint 9001)
  | "rang" -> Some (utf8_of_codepoint 9002)
  | "loz" -> Some (utf8_of_codepoint 9674)
  | "spades" -> Some (utf8_of_codepoint 9824)
  | "clubs" -> Some (utf8_of_codepoint 9827)
  | "hearts" -> Some (utf8_of_codepoint 9829)
  | "diams" -> Some (utf8_of_codepoint 9830)
  | _ -> None

let decode_entities s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec go i =
    if i >= len then ()
    else if s.[i] = '&' then
      match find_sub_from s ";" i with
      | Some j when j - i <= 12 && j > i + 1 ->
          let body = String.sub s (i + 1) (j - i - 1) in
          let decoded =
            let numeric digits base =
              let valid =
                digits <> ""
                && String.for_all
                     (fun c ->
                       (c >= '0' && c <= '9')
                       || (base = 16
                          && ((c >= 'a' && c <= 'f')
                             || (c >= 'A' && c <= 'F'))))
                     digits
              in
              if not valid then None
              else
                let cp =
                  String.fold_left
                    (fun acc c ->
                      let digit =
                        if c <= '9' then Char.code c - Char.code '0'
                        else if c <= 'F' then Char.code c - Char.code 'A' + 10
                        else Char.code c - Char.code 'a' + 10
                      in
                      min 0x110000 ((acc * base) + digit))
                    0 digits
                in
                Some
                  (utf8_of_codepoint
                     (if cp = 0 || cp > 0x10ffff
                         || (cp >= 0xd800 && cp <= 0xdfff)
                      then 0xfffd
                      else cp))
            in
            if starts_with body "#x" || starts_with body "#X" then
              numeric (String.sub body 2 (String.length body - 2)) 16
            else if starts_with body "#" then
              numeric (String.sub body 1 (String.length body - 1)) 10
            else named_entity body
          in
          (match decoded with
           | Some text ->
               Buffer.add_string buf text;
               go (j + 1)
           | None ->
               Buffer.add_char buf s.[i];
               go (i + 1))
      | _ ->
          Buffer.add_char buf s.[i];
          go (i + 1)
    else
      let rec run_end j =
        if j < len && s.[j] <> '&' then run_end (j + 1) else j
      in
      let j = run_end i in
      Buffer.add_substring buf s i (j - i);
      go j
  in
  go 0;
  Buffer.contents buf

(* ---------- tiny HTML tokenizer ---------- *)

type html_event =
  | Open_tag of string * (string * string) list * bool (* self-closing *)
  | Close_tag of string
  | Html_text of string

let parse_attrs s =
  let len = String.length s in
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0c' in
  let rec skip_ws i = if i < len && is_ws s.[i] then skip_ws (i + 1) else i in
  let rec go i acc =
    let i = skip_ws i in
    if i >= len || s.[i] = '/' then List.rev acc
    else
      let start = i in
      let rec name_end j =
        if
          j < len && s.[j] <> '=' && (not (is_ws s.[j])) && s.[j] <> '/'
          && s.[j] <> '>'
        then name_end (j + 1)
        else j
      in
      let j = name_end i in
      if j = start then go (i + 1) acc
      else
        let name = String.lowercase_ascii (String.sub s start (j - start)) in
        let j = skip_ws j in
        let value, next =
          if j < len && s.[j] = '=' then
            let j = skip_ws (j + 1) in
            if j < len && (s.[j] = '"' || s.[j] = '\'') then
              let quote = s.[j] in
              let rec value_end k =
                if k < len && s.[k] <> quote then value_end (k + 1) else k
              in
              let k = value_end (j + 1) in
              (decode_entities (String.sub s (j + 1) (k - j - 1)), min len (k + 1))
            else
              let rec value_end k =
                if k < len && (not (is_ws s.[k])) && s.[k] <> '>' then
                  value_end (k + 1)
                else k
              in
              let k = value_end j in
              (decode_entities (String.sub s j (k - j)), k)
          else ("", j)
        in
        (* htmlparser2 keeps the first occurrence of a duplicate
           attribute. *)
        if List.mem_assoc name acc then go next acc
        else go next ((name, value) :: acc)
  in
  go 0 []

let void_tags =
  [
    "area"; "base"; "br"; "col"; "embed"; "hr"; "img"; "input"; "link";
    "meta"; "param"; "source"; "track"; "wbr";
  ]

let raw_text_tags =
  [ "script"; "style"; "xmp"; "iframe"; "noembed"; "noframes" ]

let rcdata_tags = [ "textarea"; "title" ]

(* htmlparser2's openImpliesClose: opening the key tag implicitly closes
   an open element whose name is in the set, repeatedly. *)
let implied_close new_tag open_tag =
  match new_tag with
  | "tr" -> List.mem open_tag [ "tr"; "th"; "td" ]
  | "th" | "td" -> List.mem open_tag [ "th"; "td" ]
  | "thead" | "tbody" | "tfoot" ->
      List.mem open_tag [ "thead"; "tbody"; "tfoot"; "tr"; "th"; "td" ]
  | "body" -> List.mem open_tag [ "head"; "link"; "script" ]
  | "li" -> open_tag = "li"
  | "option" -> open_tag = "option"
  | "optgroup" -> List.mem open_tag [ "optgroup"; "option" ]
  | "dd" | "dt" -> List.mem open_tag [ "dd"; "dt" ]
  | "button" -> open_tag = "button"
  | "select" | "input" | "keygen" | "textarea" ->
      List.mem open_tag [ "input"; "keygen"; "textarea"; "select" ]
  | "address" | "article" | "aside" | "blockquote" | "details" | "div"
  | "dl" | "fieldset" | "figcaption" | "figure" | "footer" | "form"
  | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" | "header" | "hgroup"
  | "hr" | "listing" | "main" | "menu" | "nav" | "ol" | "p" | "plaintext"
  | "pre" | "section" | "table" | "ul" ->
      open_tag = "p"
  | _ -> false

let html_events html =
  let len = String.length html in
  let events = ref [] in
  let push event = events := event :: !events in
  let open_stack = ref [] in
  let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0c' in
  let lower_sub start length =
    String.lowercase_ascii (String.sub html start length)
  in
  let close_through name =
    if List.mem name !open_stack then
      let rec go = function
        | [] -> []
        | top :: rest ->
            push (Close_tag top);
            if top = name then rest else go rest
      in
      open_stack := go !open_stack
  in
  let emit_open name attrs self_closing =
    let rec implied () =
      match !open_stack with
      | top :: rest when implied_close name top ->
          push (Close_tag top);
          open_stack := rest;
          implied ()
      | _ -> ()
    in
    implied ();
    push (Open_tag (name, attrs, self_closing));
    if self_closing || List.mem name void_tags then push (Close_tag name)
    else open_stack := name :: !open_stack
  in
  let find_tag_end i =
    (* index of the closing '>', respecting quoted attribute values *)
    let rec go j quote =
      if j >= len then None
      else
        match quote with
        | Some q -> if html.[j] = q then go (j + 1) None else go (j + 1) quote
        | None ->
            if html.[j] = '>' then Some j
            else if html.[j] = '"' || html.[j] = '\'' then
              go (j + 1) (Some html.[j])
            else go (j + 1) None
    in
    go i None
  in
  let find_raw_close name i =
    let needle = "</" ^ name in
    let nlen = String.length needle in
    let rec go j =
      if j + nlen > len then None
      else if lower_sub j nlen = needle then
        let after = j + nlen in
        if
          after >= len || is_ws html.[after] || html.[after] = '/'
          || html.[after] = '>'
        then Some j
        else go (j + 1)
      else go (j + 1)
    in
    go i
  in
  let rec go i =
    if i >= len then ()
    else if html.[i] = '<' then
      if starts_with (String.sub html i (min 4 (len - i))) "<!--" then
        match find_sub_from html "-->" (i + 4) with
        | Some j -> go (j + 3)
        | None -> ()
      else if
        starts_with (String.sub html i (min 9 (len - i))) "<![CDATA["
      then
        match find_sub_from html "]]>" (i + 9) with
        | Some j ->
            push (Html_text (String.sub html (i + 9) (j - i - 9)));
            go (j + 3)
        | None -> ()
      else if
        i + 1 < len && (html.[i + 1] = '!' || html.[i + 1] = '?')
      then
        (* doctype / bogus comment / processing instruction *)
        match String.index_from_opt html i '>' with
        | Some j -> go (j + 1)
        | None -> ()
      else if i + 1 < len && html.[i + 1] = '/' then
        match find_tag_end (i + 2) with
        | None -> push (Html_text (decode_entities (String.sub html i (len - i))))
        | Some j ->
            let inside = trim (String.sub html (i + 2) (j - i - 2)) in
            let name =
              inside |> String.split_on_char ' ' |> List.hd
              |> String.split_on_char '\t' |> List.hd
              |> String.lowercase_ascii
            in
            if name <> "" then close_through name;
            go (j + 1)
      else if
        i + 1 < len
        && ((html.[i + 1] >= 'a' && html.[i + 1] <= 'z')
           || (html.[i + 1] >= 'A' && html.[i + 1] <= 'Z'))
      then
        match find_tag_end (i + 1) with
        | None -> push (Html_text (decode_entities (String.sub html i (len - i))))
        | Some j ->
            let inside = String.sub html (i + 1) (j - i - 1) in
            let inside_trim = trim inside in
            let self_closing = ends_with inside_trim "/" in
            let body =
              if self_closing then
                String.sub inside_trim 0 (String.length inside_trim - 1)
              else inside_trim
            in
            let name, rest =
              let rec name_end k =
                if
                  k < String.length body && (not (is_ws body.[k]))
                  && body.[k] <> '/'
                then name_end (k + 1)
                else k
              in
              let k = name_end 0 in
              ( String.lowercase_ascii (String.sub body 0 k),
                String.sub body k (String.length body - k) )
            in
            emit_open name (parse_attrs rest) self_closing;
            if
              (not self_closing)
              && (List.mem name raw_text_tags || List.mem name rcdata_tags)
            then begin
              match find_raw_close name (j + 1) with
              | Some close_start ->
                  let content =
                    String.sub html (j + 1) (close_start - j - 1)
                  in
                  if content <> "" then
                    push
                      (Html_text
                         (if List.mem name rcdata_tags then
                            decode_entities content
                          else content));
                  go close_start
              | None ->
                  let content = String.sub html (j + 1) (len - j - 1) in
                  if content <> "" then
                    push
                      (Html_text
                         (if List.mem name rcdata_tags then
                            decode_entities content
                          else content))
            end
            else if (not self_closing) && name = "plaintext" then begin
              let content = String.sub html (j + 1) (len - j - 1) in
              if content <> "" then push (Html_text content)
            end
            else go (j + 1)
      else begin
        push (Html_text "<");
        go (i + 1)
      end
    else
      let j =
        match String.index_from_opt html i '<' with
        | Some j -> j
        | None -> len
      in
      push (Html_text (decode_entities (String.sub html i (j - i))));
      go j
  in
  go 0;
  (* htmlparser2 closes every still-open element at end of input. *)
  List.iter (fun name -> push (Close_tag name)) !open_stack;
  List.rev !events

let attr name attrs = List.assoc_opt name attrs

let slice_bytes value maximum =
  if String.length value <= maximum then value
  else
    let rec back i =
      if i <= 0 then 0
      else
        let c = Char.code value.[i] in
        if c < 0x80 || c >= 0xc0 then i else back (i - 1)
    in
    String.sub value 0 (back maximum)

(* ---------- webfetch ---------- *)

module Webfetch = struct
  let name = "webfetch"
  let id = "opencode.tool.webfetch"
  let codemode = false
  let max_response_bytes = 5 * 1024 * 1024
  let default_timeout_seconds = 30.
  let max_timeout_seconds = 120.
  let max_redirects = 10

  let description =
    "Fetch content from an HTTP or HTTPS URL and return it as text, \
     markdown, or HTML. Markdown is the default.\n\n\
     Use a more targeted tool when one is available. This tool is \
     read-only. Large text results may be replaced with a preview while \
     the complete output is retained in managed storage."

  type format = Text | Markdown | Html

  let format_to_string = function
    | Text -> "text"
    | Markdown -> "markdown"
    | Html -> "html"

  let format_of_string = function
    | "text" -> Some Text
    | "markdown" -> Some Markdown
    | "html" -> Some Html
    | _ -> None

  type input = { url : string; format : format; timeout : float option }

  let default_input url = { url; format = Markdown; timeout = None }

  type output = { content_type : string; output : string }

  type result = {
    output : output;
    content : string;
    metadata_content_type : string;
  }

  let failure_message (input : input) = "Unable to fetch " ^ input.url

  let url_parameter = "The HTTP or HTTPS URL to fetch content from"

  let format_parameter =
    "The format to return the content in. Defaults to markdown."

  let timeout_parameter =
    Printf.sprintf "Optional timeout in seconds (maximum: %d)"
      (int_of_float max_timeout_seconds)

  let accept_header = function
    | Markdown ->
        "text/markdown;q=1.0, text/x-markdown;q=0.9, text/plain;q=0.8, \
         text/html;q=0.7, */*;q=0.1"
    | Text -> "text/plain;q=1.0, text/markdown;q=0.9, text/html;q=0.8, */*;q=0.1"
    | Html ->
        "text/html;q=1.0, application/xhtml+xml;q=0.9, text/plain;q=0.8, \
         text/markdown;q=0.7, */*;q=0.1"

  let user_agent =
    "Mozilla/5.0 AppleWebKit/537.36 (KHTML, like Gecko); compatible; \
     OpenCode-User/1.0; +https://opencode.ai"

  let headers format agent =
    [
      ("User-Agent", agent);
      ("Accept", accept_header format);
      ("Accept-Language", "en-US,en;q=0.9");
    ]

  (* Rules match the URL as written, without the fragment. *)
  let strip_fragment url =
    match String.index_opt url '#' with
    | Some i -> String.sub url 0 i
    | None -> url

  let scheme_of url =
    match split_once url "://" with
    | Some (scheme, _) -> Some (String.lowercase_ascii scheme)
    | None -> None

  let authority_of url =
    match split_once url "://" with
    | None -> None
    | Some (_, rest) ->
        let stop =
          List.fold_left
            (fun acc sep ->
              match String.index_opt rest sep with
              | Some i -> min acc i
              | None -> acc)
            (String.length rest) [ '/'; '?'; '#' ]
        in
        Some (String.sub rest 0 stop)

  let validate_url url =
    (* WHATWG URL parsing (new URL): tabs/newlines are removed,
       spaces percent-encode, the scheme is case-insensitive, and
       only a non-empty username/password counts as credentials. *)
    let url =
      let buffer = Buffer.create (String.length url) in
      String.iter
        (fun c ->
          if c <> '\t' && c <> '\n' && c <> '\r' then
            Buffer.add_char buffer c)
        url;
      trim (Buffer.contents buffer)
    in
    match scheme_of url with
    | Some ("http" | "https") -> (
        match authority_of url with
        | Some authority when authority <> "" ->
            let userinfo =
              match String.rindex_opt authority '@' with
              | Some i -> String.sub authority 0 i
              | None -> ""
            in
            let host =
              match String.rindex_opt authority '@' with
              | Some i ->
                  String.sub authority (i + 1)
                    (String.length authority - i - 1)
              | None -> authority
            in
            if host = "" || String.contains host ' ' then Error "Invalid URL"
            else if
              (match String.rindex_opt host ':' with
               | Some i when not (String.contains host ']') ->
                   let port =
                     String.sub host (i + 1) (String.length host - i - 1)
                   in
                   port <> ""
                   && (match int_of_string_opt port with
                       | Some value -> value > 65535
                       | None -> true)
               | _ -> false)
            then Error "Invalid URL"
            else if userinfo <> "" then
              Error "URL must not include credentials"
            else Ok ()
        | _ -> Error "Invalid URL")
    | Some _ -> Error "URL must use http:// or https://"
    | None ->
        (* A scheme without // (mailto:, data:) still parses as a URL
           in the original and fails the protocol check. *)
        let has_scheme =
          match String.index_opt url ':' with
          | Some colon when colon > 0 ->
              String.for_all
                (fun c ->
                  (c >= 'a' && c <= 'z')
                  || (c >= 'A' && c <= 'Z')
                  || (c >= '0' && c <= '9')
                  || List.mem c [ '+'; '-'; '.' ])
                (String.sub url 0 colon)
          | _ -> false
        in
        if has_scheme then Error "URL must use http:// or https://"
        else Error "Invalid URL"

  let timeout_text timeout =
    if Float.is_integer timeout then string_of_int (int_of_float timeout)
    else string_of_float timeout

  (* permission.assert metadata is the input itself: url as
     written, format, and timeout as a number when present. *)
  let metadata_of_input (input : input) url =
    ( [ ("url", url); ("format", format_to_string input.format) ]
      @ (match input.timeout with
         | Some timeout -> [ ("timeout", timeout_text timeout) ]
         | None -> []),
      Json.Object
        ([ ("url", Json.String url);
           ("format", Json.String (format_to_string input.format)) ]
        @ (match input.timeout with
           | Some timeout ->
               [ ("timeout", Json.Number (timeout_text timeout)) ]
           | None -> [])) )

  let permission_request (input : input) =
    let url = strip_fragment input.url in
    let metadata, metadata_json = metadata_of_input input input.url in
    {
      action = name;
      resources = [ url ];
      save = Permission.site url;
      metadata;
      metadata_json = Some metadata_json;
    }

  (* assertNotDenied for a redirect target carries the same input
     metadata with the target URL (webfetch.ts check). *)
  let redirect_request (input : input) next =
    let metadata, metadata_json = metadata_of_input input next in
    {
      action = name;
      resources = [ next ];
      save = [];
      metadata;
      metadata_json = Some metadata_json;
    }

  (* Resolve a Location header against the current URL with WHATWG
     URL semantics (the original's [new URL(location, url)] with the
     hash cleared): tab/newline removal, backslashes as slashes for
     special schemes, dot-segment removal (including %2e forms),
     scheme/host lowercasing, default-port removal, empty-path slash,
     and percent-encoding of spaces, controls, and non-ASCII bytes in
     path and query. *)
  let resolve_redirect ~current location =
    let clean text =
      let buffer = Buffer.create (String.length text) in
      String.iter
        (fun c ->
          if c <> '\t' && c <> '\n' && c <> '\r' then
            Buffer.add_char buffer c)
        text;
      trim (Buffer.contents buffer)
    in
    let encode text =
      let buffer = Buffer.create (String.length text) in
      String.iter
        (fun c ->
          let code = Char.code c in
          if
            code <= 0x20 || code > 0x7e
            || List.mem c [ '"'; '<'; '>'; '`'; '^'; '{'; '}'; '|' ]
          then Printf.bprintf buffer "%%%02X" code
          else Buffer.add_char buffer c)
        text;
      Buffer.contents buffer
    in
    let remove_dot_segments path =
      let is_dot segment =
        let lower = String.lowercase_ascii segment in
        lower = "." || lower = "%2e"
      in
      let is_dotdot segment =
        let lower = String.lowercase_ascii segment in
        lower = ".." || lower = ".%2e" || lower = "%2e." || lower = "%2e%2e"
      in
      let trailing =
        ends_with path "/" || ends_with path "/." || ends_with path "/.."
        || is_dot (Filename.basename path)
        || is_dotdot (Filename.basename path)
      in
      let parts = String.split_on_char '/' path in
      let rec normalize acc = function
        | [] -> List.rev acc
        | "" :: rest -> normalize acc rest
        | segment :: rest when is_dot segment -> normalize acc rest
        | segment :: rest when is_dotdot segment -> (
            match acc with
            | _ :: tail -> normalize tail rest
            | [] -> normalize [] rest)
        | segment :: rest -> normalize (segment :: acc) rest
      in
      let segments = normalize [] parts in
      "/"
      ^ String.concat "/" segments
      ^ if trailing && segments <> [] then "/" else ""
    in
    let parse_absolute url =
      (* scheme://authority/path?query, fragment already stripped *)
      match split_once url "://" with
      | None -> None
      | Some (scheme, rest) ->
          let authority, tail =
            let stop =
              List.fold_left
                (fun acc sep ->
                  match String.index_opt rest sep with
                  | Some i -> min acc i
                  | None -> acc)
                (String.length rest) [ '/'; '?'; '\\' ]
            in
            ( String.sub rest 0 stop,
              String.sub rest stop (String.length rest - stop) )
          in
          let path, query =
            match String.index_opt tail '?' with
            | Some i ->
                ( String.sub tail 0 i,
                  Some
                    (String.sub tail (i + 1) (String.length tail - i - 1)) )
            | None -> (tail, None)
          in
          Some (String.lowercase_ascii scheme, authority, path, query)
    in
    let normalize_authority scheme authority =
      let userinfo, hostport =
        match String.rindex_opt authority '@' with
        | Some i ->
            ( Some (String.sub authority 0 (i + 1)),
              String.sub authority (i + 1)
                (String.length authority - i - 1) )
        | None -> (None, authority)
      in
      let hostport =
        if starts_with hostport "[" then
          match String.index_opt hostport ']' with
          | Some i ->
              String.lowercase_ascii (String.sub hostport 0 (i + 1))
              ^ String.sub hostport (i + 1)
                  (String.length hostport - i - 1)
          | None -> String.lowercase_ascii hostport
        else
          match String.rindex_opt hostport ':' with
          | Some i ->
              String.lowercase_ascii (String.sub hostport 0 i)
              ^ String.sub hostport i (String.length hostport - i)
          | None -> String.lowercase_ascii hostport
      in
      let hostport =
        let default_port =
          match scheme with "http" -> Some ":80" | "https" -> Some ":443" | _ -> None
        in
        match default_port with
        | Some suffix when ends_with hostport suffix ->
            String.sub hostport 0
              (String.length hostport - String.length suffix)
        | _ -> hostport
      in
      Option.value userinfo ~default:"" ^ hostport
    in
    let render scheme authority path query =
      let path =
        let path = String.map (fun c -> if c = '\\' then '/' else c) path in
        if path = "" then "/" else remove_dot_segments path
      in
      scheme ^ "://" ^ normalize_authority scheme authority ^ encode path
      ^
      match query with
      | Some query -> "?" ^ encode query
      | None -> ""
    in
    let location = strip_fragment (clean location) in
    let base = parse_absolute (strip_fragment (clean current)) in
    let scheme_of_location =
      (* A scheme is ALPHA *( ALPHA / DIGIT / + / - / . ) followed by
         ':'; a colon later in a relative path does not count. *)
      let length = String.length location in
      let rec scan index =
        if index >= length then None
        else
          let c = location.[index] in
          if c = ':' && index > 0 then
            Some (String.lowercase_ascii (String.sub location 0 index))
          else if
            (c >= 'a' && c <= 'z')
            || (c >= 'A' && c <= 'Z')
            || (index > 0
               && ((c >= '0' && c <= '9') || List.mem c [ '+'; '-'; '.' ]))
          then scan (index + 1)
          else None
      in
      scan 0
    in
    match (scheme_of_location, base) with
    | Some scheme, _ when scheme = "http" || scheme = "https" -> (
        (* Absolute special-scheme URL; slashes after the colon are
           lenient in WHATWG parsing (https:example.com, https:/x). *)
        let rest =
          String.sub location (String.length scheme + 1)
            (String.length location - String.length scheme - 1)
        in
        let rest =
          let rec strip_slashes text =
            if starts_with text "/" || starts_with text "\\" then
              strip_slashes (String.sub text 1 (String.length text - 1))
            else text
          in
          strip_slashes rest
        in
        match parse_absolute (scheme ^ "://" ^ rest) with
        | Some (scheme, authority, path, query) ->
            render scheme authority path query
        | None -> location)
    | Some _, _ ->
        (* Non-special scheme: returned as written; validate_url
           rejects it with the original wording. *)
        location
    | None, Some (scheme, authority, base_path, base_query) ->
        let location =
          String.map (fun c -> if c = '\\' then '/' else c) location
        in
        if starts_with location "//" then
          match parse_absolute (scheme ^ ":" ^ location) with
          | Some (scheme, authority, path, query) ->
              render scheme authority path query
          | None -> location
        else if location = "" then
          render scheme authority base_path base_query
        else if starts_with location "?" then
          render scheme authority base_path
            (Some (String.sub location 1 (String.length location - 1)))
        else if starts_with location "/" then
          let path, query =
            match String.index_opt location '?' with
            | Some i ->
                ( String.sub location 0 i,
                  Some
                    (String.sub location (i + 1)
                       (String.length location - i - 1)) )
            | None -> (location, None)
          in
          render scheme authority path query
        else
          let path, query =
            match String.index_opt location '?' with
            | Some i ->
                ( String.sub location 0 i,
                  Some
                    (String.sub location (i + 1)
                       (String.length location - i - 1)) )
            | None -> (location, None)
          in
          let directory =
            match String.rindex_opt base_path '/' with
            | Some i -> String.sub base_path 0 (i + 1)
            | None -> "/"
          in
          render scheme authority (directory ^ path) query
    | None, None -> location

  (* WHATWG URL normalization of the URL actually fetched (the
     original's fetch parses it): tab/newline removal, leading and
     trailing C0/space trim, lenient special-scheme slashes and
     backslashes, host lowercasing, default-port removal,
     dot-segment removal, and percent-encoding of spaces and
     non-ASCII bytes in path/query. Permission resources keep the
     URL as written; only the request uses this form. *)
  let normalize_url raw =
    let raw = strip_fragment raw in
    let cleaned =
      let buffer = Buffer.create (String.length raw) in
      String.iter
        (fun c ->
          if c <> '\t' && c <> '\n' && c <> '\r' then
            Buffer.add_char buffer c)
        raw;
      let text = Buffer.contents buffer in
      let start = ref 0 in
      while
        !start < String.length text && Char.code text.[!start] <= 0x20
      do
        incr start
      done;
      let stop = ref (String.length text) in
      while !stop > !start && Char.code text.[!stop - 1] <= 0x20 do
        decr stop
      done;
      String.sub text !start (!stop - !start)
    in
    let lower = String.lowercase_ascii cleaned in
    let fix scheme =
      let prefix = scheme ^ ":" in
      if String.starts_with ~prefix lower then
        let rest =
          String.sub cleaned (String.length prefix)
            (String.length cleaned - String.length prefix)
        in
        let rest =
          String.map (fun c -> if c = '\\' then '/' else c) rest
        in
        let rec strip_slashes text =
          if String.starts_with ~prefix:"/" text then
            strip_slashes (String.sub text 1 (String.length text - 1))
          else text
        in
        Some (scheme ^ "://" ^ strip_slashes rest)
      else None
    in
    let url =
      match fix "https" with
      | Some url -> url
      | None -> Option.value (fix "http") ~default:cleaned
    in
    (* Rendering the URL against itself applies the redirect
       resolver's WHATWG normalization to the base. *)
    match scheme_of url with
    | Some ("http" | "https") -> resolve_redirect ~current:url ""
    | _ -> url

  (* ---------- HTML conversion ---------- *)

  let omitted_tags =
    [ "script"; "style"; "noscript"; "iframe"; "object"; "embed" ]

  let extract_text_from_html html =
    let buf = Buffer.create (String.length html) in
    let skip = ref 0 in
    List.iter
      (function
        | Open_tag (tag, _, self_closing) ->
            if !skip > 0 || List.mem tag omitted_tags then
              if not self_closing then incr skip
        | Close_tag _ -> if !skip > 0 then decr skip
        | Html_text text -> if !skip = 0 then Buffer.add_string buf text)
      (html_events html);
    trim (Buffer.contents buf)

  (* HTML to Markdown conversion, ported 1:1 from the original
     packages/core/src/tool/html-markdown.ts state machine. *)
  let markdown_omitted =
    [
      "script"; "style"; "noscript"; "iframe"; "object"; "embed"; "meta";
      "link"; "template";
    ]

  let markdown_blocks =
    [
      "address"; "article"; "aside"; "details"; "dialog"; "div"; "dl";
      "fieldset"; "figcaption"; "figure"; "footer"; "form"; "header";
      "main"; "nav"; "p"; "section"; "summary";
    ]

  let content_bytes = max_response_bytes - (64 * 1024)

  let is_js_space_at s i =
    (* ASCII whitespace plus the common Unicode space separators, as
       matched by JavaScript String.prototype.trim. *)
    let c = s.[i] in
    if
      c = ' ' || c = '\t' || c = '\n' || c = '\x0b' || c = '\x0c'
      || c = '\r'
    then 1
    else if starts_with (String.sub s i (min 2 (String.length s - i))) "\xc2\xa0"
    then 2
    else if
      List.exists
        (fun seq ->
          starts_with (String.sub s i (min 3 (String.length s - i))) seq)
        [
          "\xe1\x9a\x80"; "\xe2\x80\x80"; "\xe2\x80\x81"; "\xe2\x80\x82";
          "\xe2\x80\x83"; "\xe2\x80\x84"; "\xe2\x80\x85"; "\xe2\x80\x86";
          "\xe2\x80\x87"; "\xe2\x80\x88"; "\xe2\x80\x89"; "\xe2\x80\x8a";
          "\xe2\x80\xa8"; "\xe2\x80\xa9"; "\xe2\x80\xaf"; "\xe2\x81\x9f";
          "\xe3\x80\x80"; "\xef\xbb\xbf";
        ]
    then 3
    else 0

  let trim_js s =
    let len = String.length s in
    let rec left i =
      if i >= len then i
      else
        let width = is_js_space_at s i in
        if width = 0 then i else left (i + width)
    in
    let start = left 0 in
    let rec right i =
      if i <= start then i
      else
        (* find the start of the last code point *)
        let rec back j =
          if j <= start then start
          else
            let c = Char.code s.[j - 1] in
            if c < 0x80 || c >= 0xc0 then j - 1 else back (j - 1)
        in
        let j = back i in
        if is_js_space_at s j > 0 then right j else i
    in
    let stop = right len in
    if stop <= start then "" else String.sub s start (stop - start)

  let replace_ws_runs s replacement =
    (* [\t\r\n ]+ -> replacement *)
    let buf = Buffer.create (String.length s) in
    let rec go i in_run =
      if i < String.length s then
        let c = s.[i] in
        if c = '\t' || c = '\r' || c = '\n' || c = ' ' then begin
          if not in_run then Buffer.add_string buf replacement;
          go (i + 1) true
        end
        else begin
          Buffer.add_char buf c;
          go (i + 1) false
        end
    in
    go 0 false;
    Buffer.contents buf

  let escape_with s chars =
    let buf = Buffer.create (String.length s + 8) in
    let len = String.length s in
    let table = Array.make 256 false in
    List.iter (fun c -> table.(Char.code c) <- true) chars;
    let rec go i =
      if i < len then
        if table.(Char.code s.[i]) then begin
          Buffer.add_char buf '\\';
          Buffer.add_char buf s.[i];
          go (i + 1)
        end
        else
          let rec run_end j =
            if j < len && not table.(Char.code s.[j]) then run_end (j + 1)
            else j
          in
          let j = run_end i in
          Buffer.add_substring buf s i (j - i);
          go j
    in
    go 0;
    Buffer.contents buf

  type md_link = { href : string; title : string option }

  type md_marker = {
    index : int;
    block : int;
    mutable leading_space : bool;
    previous : md_marker option;
  }

  type md_code = {
    inline : bool;
    text : Buffer.t;
    mutable language : string option;
  }

  type md_list = {
    ordered : bool;
    mutable next : int;
    previous : md_list option;
  }

  type md_item = { indent : string; previous : md_item option }

  type md_table = {
    start : int;
    rows : string list list ref;
    mutable row : string list ref option;
    mutable caption : string option;
    mutable fallback : bool;
    previous : md_table option;
  }

  type md_details = {
    open_ : bool;
    mutable summary : bool;
    previous : md_details option;
  }

  type md_frame = {
    mutable suppressed : bool;
    mutable link : md_link option;
    mutable suspended_link : md_link option;
    mutable marker : md_marker option;
    mutable code : md_code option;
    mutable link_code : md_code option;
    mutable resumed_code : md_code option;
    mutable list : md_list option;
    mutable item : md_item option;
    mutable table : md_table option;
    mutable cell_start : int option;
    mutable caption_start : int option;
    mutable details : md_details option;
  }

  let new_frame suppressed =
    {
      suppressed;
      link = None;
      suspended_link = None;
      marker = None;
      code = None;
      link_code = None;
      resumed_code = None;
      list = None;
      item = None;
      table = None;
      cell_start = None;
      caption_start = None;
      details = None;
    }

  type md_chunk = { mutable text : string; mutable raw : bool }

  let parse_int_js value =
    let len = String.length value in
    let rec skip i =
      if
        i < len
        && (value.[i] = ' ' || value.[i] = '\t' || value.[i] = '\n'
           || value.[i] = '\r')
      then skip (i + 1)
      else i
    in
    let i = skip 0 in
    let sign, i =
      if i < len && value.[i] = '-' then (-1, i + 1)
      else if i < len && value.[i] = '+' then (1, i + 1)
      else (1, i)
    in
    let rec digits j acc =
      if j < len && value.[j] >= '0' && value.[j] <= '9' then
        digits (j + 1) ((acc * 10) + Char.code value.[j] - Char.code '0')
      else (j, acc)
    in
    let j, acc = digits i 0 in
    if j = i then None else Some (sign * acc)

  let convert_html_to_markdown html =
    let chunks = ref (Array.make 1024 { text = ""; raw = false }) in
    let chunk_count = ref 0 in
    let push_chunk text =
      if !chunk_count >= Array.length !chunks then begin
        let grown = Array.make (Array.length !chunks * 2) { text = ""; raw = false } in
        Array.blit !chunks 0 grown 0 !chunk_count;
        chunks := grown
      end;
      !chunks.(!chunk_count) <- { text; raw = false };
      incr chunk_count
    in
    let stack : md_frame list ref = ref [] in
    let pending_space = ref false in
    let pending_indent = ref "" in
    let last = ref "" in
    let quote_depth = ref 0 in
    let needs_quote_prefix = ref false in
    let block_count = ref 0 in
    let depth = ref 0 in
    let stopped = ref false in
    let output_bytes = ref 0 in
    let active_code : md_code option ref = ref None in
    let active_link : md_link option ref = ref None in
    let link_open = ref false in
    let active_marker : md_marker option ref = ref None in
    let active_list : md_list option ref = ref None in
    let active_item : md_item option ref = ref None in
    let active_table : md_table option ref = ref None in
    let active_cell = ref false in
    let table_depth = ref 0 in
    let fallback_suppressed_depth = ref 0 in
    let fallback_omitted_depth = ref 0 in
    let active_details : md_details option ref = ref None in
    let append ?(content = false) value =
      let limit = if content then content_bytes else max_response_bytes in
      if value <> "" && !output_bytes < limit then begin
        let bytes = String.length value in
        let remaining = limit - !output_bytes in
        let next =
          if bytes <= remaining then value else slice_bytes value remaining
        in
        if next <> "" then begin
          push_chunk next;
          output_bytes := !output_bytes + String.length next;
          last := String.sub next (String.length next - 1) 1
        end
      end
    in
    let append_raw value =
      let before = !chunk_count in
      append value;
      if !chunk_count > before then !chunks.(!chunk_count - 1).raw <- true
    in
    let take start =
      let parts = ref [] in
      for i = !chunk_count - 1 downto start do
        parts := !chunks.(i).text :: !parts
      done;
      let value = String.concat "" !parts in
      chunk_count := start;
      output_bytes := !output_bytes - String.length value;
      value
    in
    let quote_prefix () = String.concat "" (List.init (min 8 !quote_depth) (fun _ -> "> ")) in
    let prefix_quote () =
      if !needs_quote_prefix && !quote_depth > 0 && not !active_cell then begin
        append (quote_prefix ());
        needs_quote_prefix := false
      end
    in
    let rec flush_space () =
      if !pending_space then begin
        let handled =
          match !active_marker with
          | Some marker
            when !chunk_count = marker.index + 1 && !last <> " "
                 && !last <> "\n" && marker.index >= 0 ->
              let chunk = !chunks.(marker.index) in
              if not chunk.raw then chunk.text <- " " ^ chunk.text;
              incr output_bytes;
              marker.leading_space <- true;
              true
          | _ -> false
        in
        if not handled && !last <> "" && !last <> "\n" && !last <> " " then
          append " ";
        pending_space := false
      end
    and inline ?(open_ = false) ?(content = false) value =
      if open_ then flush_space ();
      prefix_quote ();
      if !pending_indent <> "" then begin
        append !pending_indent;
        pending_indent := ""
      end;
      (match !active_link with
       | Some _ when not !link_open ->
           append "[";
           link_open := true
       | _ -> ());
      append ~content value
    and destination value =
      replace_ws_runs (escape_with value [ '\\'; '('; ')' ]) "%20"
    and title_text = function
      | None -> ""
      | Some value ->
          let normalized = trim_js (replace_ws_runs value " ") in
          if normalized = "" && value = "" then ""
          else " \"" ^ escape_with normalized [ '\\'; '"' ] ^ "\""
    and close_link link =
      append ("](" ^ destination link.href ^ title_text link.title ^ ")")
    and block () =
      (match !active_link with
       | Some link when !link_open ->
           close_link link;
           link_open := false
       | _ -> ());
      pending_space := false;
      append "\n\n";
      incr block_count;
      needs_quote_prefix := !quote_depth > 0;
      pending_indent :=
        (match !active_item with Some item -> item.indent | None -> "")
    and suspend_link frame =
      match !active_link with
      | None -> ()
      | Some link ->
          frame.suspended_link <- Some link;
          block ();
          active_link := None;
          link_open := false
    and text value =
      match !active_code with
      | Some code -> Buffer.add_string code.text value
      | None ->
          let len = String.length value in
          let rec go i =
            if i < len then
              let c = value.[i] in
              if c = '\t' || c = '\n' || c = '\x0c' || c = '\r' || c = ' '
              then begin
                pending_space := true;
                go (i + 1)
              end
              else
                let rec part_end j =
                  if
                    j < len
                    && not
                         (List.mem value.[j]
                            [ '\t'; '\n'; '\x0c'; '\r'; ' ' ])
                  then part_end (j + 1)
                  else j
                in
                let j = part_end i in
                let part = String.sub value i (j - i) in
                let escaped =
                  escape_with part
                    [ '\\'; '`'; '*'; '_'; '['; ']'; '<'; '>'; '|'; '~' ]
                in
                let escaped =
                  if
                    String.length part > 0
                    && List.mem part.[0] [ '#'; '+'; '-' ]
                  then "\\" ^ escaped
                  else escaped
                in
                let escaped =
                  let rec digits k =
                    if k < String.length part && part.[k] >= '0'
                       && part.[k] <= '9'
                    then digits (k + 1)
                    else k
                  in
                  let k = digits 0 in
                  if k > 0 && k < String.length part && part.[k] = '.' then
                    (* the dot is unescaped in [escaped] at the same
                       offset, since digits are never escaped *)
                    String.sub escaped 0 k ^ "\\."
                    ^ String.sub escaped (k + 1)
                        (String.length escaped - k - 1)
                  else escaped
                in
                inline ~open_:true ~content:true escaped;
                go j
          in
          go 0
    and finish_code (code : md_code) =
      let code_text = Buffer.contents code.text in
      if code.inline && code_text = "" then ()
      else begin
        let backticks = ref 0 and tildes = ref 0 in
        let current_backticks = ref 0 and current_tildes = ref 0 in
        String.iter
          (fun c ->
            current_backticks := if c = '`' then !current_backticks + 1 else 0;
            current_tildes := if c = '~' then !current_tildes + 1 else 0;
            backticks := max !backticks !current_backticks;
            tildes := max !tildes !current_tildes)
          code_text;
        if code.inline then begin
          let fence = String.make (max 1 (!backticks + 1)) '`' in
          flush_space ();
          prefix_quote ();
          let available =
            max 0 (content_bytes - !output_bytes - (String.length fence * 2))
          in
          let rec fit payload =
            if payload <> "" then begin
              let all_spaces =
                let rec go i =
                  i >= String.length payload || (payload.[i] = ' ' && go (i + 1))
                in
                go 0
              in
              let padding =
                if
                  (not all_spaces)
                  && (payload.[0] = ' ' || payload.[0] = '`'
                     || payload.[String.length payload - 1] = ' '
                     || payload.[String.length payload - 1] = '`')
                then " "
                else ""
              in
              let bytes = String.length payload in
              if bytes + (String.length padding * 2) <= available then
                append_raw (fence ^ padding ^ payload ^ padding ^ fence)
              else fit (slice_bytes payload (bytes - 1))
            end
          in
          fit (slice_bytes code_text available)
        end
        else if !active_cell then text code_text
        else begin
          let marker = if !backticks <= !tildes then '`' else '~' in
          let run = if marker = '`' then !backticks else !tildes in
          let fence = String.make (max 3 (run + 1)) marker in
          block ();
          let prefix =
            fence ^ Option.value code.language ~default:"" ^ "\n"
          in
          let quote = if !quote_depth > 0 then quote_prefix () else "" in
          let rec fit payload =
            let candidate =
              prefix ^ payload
              ^ (if ends_with payload "\n" then "" else "\n")
              ^ fence
            in
            let value =
              if quote = "" then candidate
              else
                String.split_on_char '\n' candidate
                |> List.map (fun line -> quote ^ line)
                |> String.concat "\n"
            in
            let value_bytes = String.length value in
            if !output_bytes + value_bytes <= content_bytes then begin
              append_raw value;
              block ()
            end
            else if payload <> "" then begin
              let excess =
                value_bytes - max 0 (content_bytes - !output_bytes)
              in
              fit
                (slice_bytes payload
                   (max 0 (String.length payload - excess)))
            end
          in
          fit code_text
        end
      end
    in
    let inline_marker = function
      | "strong" | "b" -> Some "**"
      | "em" | "i" -> Some "*"
      | "s" | "strike" | "del" -> Some "~~"
      | _ -> None
    in
    let language_of_class value =
      let capture_at i =
        let rec go j =
          if
            j < String.length value
            && not (List.mem value.[j] [ ' '; '\t'; '\n'; '\x0c'; '\r' ])
          then go (j + 1)
          else j
        in
        let j = go i in
        if j = i then None else Some (String.sub value i (j - i))
      in
      let rec search i =
        if i >= String.length value then None
        else if starts_with (String.sub value i (min 9 (String.length value - i))) "language-"
        then capture_at (i + 9)
        else if starts_with (String.sub value i (min 5 (String.length value - i))) "lang-"
        then capture_at (i + 5)
        else search (i + 1)
      in
      search 0
    in
    let find_frame predicate = List.find_opt predicate !stack in
    let on_open name attrs =
      incr depth;
      if !depth > 10_000 then begin
        (match !stack with
         | top :: _ when top.suppressed ->
             let total = List.length !stack in
             let rec visible index = function
               | [] -> -1
               | frame :: _ when not frame.suppressed -> total - 1 - index
               | _ :: rest -> visible (index + 1) rest
             in
             fallback_suppressed_depth := visible 0 !stack + 2
         | _ -> ());
        active_code := None;
        stopped := true
      end;
      if !stopped then begin
        if List.mem name markdown_omitted then incr fallback_omitted_depth
        else pending_space := true
      end
      else begin
        let parent_suppressed =
          match !stack with top :: _ -> top.suppressed | [] -> false
        in
        let frame =
          new_frame (parent_suppressed || List.mem name markdown_omitted)
        in
        let hidden =
          attr "hidden" attrs <> None
          || (match attr "aria-hidden" attrs with
              | Some value -> String.lowercase_ascii value = "true"
              | None -> false)
          || name = "head"
        in
        let details = !active_details in
        if
          hidden
          || (match details with
              | Some details ->
                  (not details.open_) && (not details.summary)
                  && name <> "summary"
              | None -> false)
        then frame.suppressed <- true;
        stack := frame :: !stack;
        if not frame.suppressed then begin
          match !active_code with
          | Some code when not code.inline ->
              if name = "br" then Buffer.add_char code.text '\n';
              if name = "code" then
                (match attr "class" attrs with
                 | Some class_ ->
                     (match language_of_class class_ with
                      | Some language -> code.language <- Some language
                      | None -> ())
                 | None -> ())
          | _ -> (
              match name with
              | "details" ->
                  let details =
                    {
                      open_ = attr "open" attrs <> None;
                      summary = false;
                      previous = !active_details;
                    }
                  in
                  frame.details <- Some details;
                  active_details := Some details;
                  block ()
              | "summary" ->
                  (match details with
                   | Some details -> details.summary <- true
                   | None -> ());
                  block ()
              | "pre" ->
                  suspend_link frame;
                  let code =
                    { inline = false; text = Buffer.create 64; language = None }
                  in
                  frame.code <- Some code;
                  active_code := Some code
              | "code" -> (
                  match !active_code with
                  | Some code when code.inline -> ()
                  | _ ->
                      let code =
                        {
                          inline = true;
                          text = Buffer.create 64;
                          language = None;
                        }
                      in
                      frame.code <- Some code;
                      active_code := Some code)
              | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" ->
                  block ();
                  inline
                    (String.make (Char.code name.[1] - Char.code '0') '#'
                    ^ " ")
              | _ when List.mem name markdown_blocks ->
                  suspend_link frame;
                  if not (name = "p" && !last = " ") then block ()
              | "br" ->
                  pending_space := false;
                  inline "  \n";
                  needs_quote_prefix := !quote_depth > 0
              | "hr" ->
                  block ();
                  inline "---";
                  block ()
              | _ when inline_marker name <> None ->
                  let marker = Option.get (inline_marker name) in
                  inline ~open_:true marker;
                  let frame_marker =
                    {
                      index = !chunk_count - 1;
                      block = !block_count;
                      leading_space = false;
                      previous = !active_marker;
                    }
                  in
                  frame.marker <- Some frame_marker;
                  active_marker := Some frame_marker
              | "a" ->
                  (match (!active_link, !active_code) with
                   | Some link, Some code when code.inline -> (
                       let parent =
                         find_frame (fun candidate ->
                             (match candidate.link with
                              | Some candidate_link -> candidate_link == link
                              | None -> false)
                             &&
                             match candidate.link_code with
                             | Some candidate_code -> candidate_code == code
                             | None -> false)
                       in
                       match parent with
                       | Some parent ->
                           finish_code code;
                           if !link_open then close_link link;
                           active_code := parent.resumed_code;
                           parent.link <- None;
                           parent.link_code <- None;
                           active_link := None;
                           link_open := false
                       | None -> ())
                   | _ -> ());
                  (match !active_code with
                   | Some code when code.inline ->
                       frame.resumed_code <- Some code;
                       if Buffer.length code.text > 0 then finish_code code;
                       Buffer.clear code.text;
                       active_code := None;
                       let link =
                         {
                           href = Option.value (attr "href" attrs) ~default:"";
                           title = attr "title" attrs;
                         }
                       in
                       frame.link <- Some link;
                       active_link := Some link;
                       link_open := true;
                       inline ~open_:true "[";
                       let link_code =
                         {
                           inline = true;
                           text = Buffer.create 64;
                           language = None;
                         }
                       in
                       frame.link_code <- Some link_code;
                       active_code := Some link_code
                   | _ ->
                       (match !active_link with
                        | Some link ->
                            if !link_open then close_link link;
                            (match
                               find_frame (fun candidate ->
                                   match candidate.link with
                                   | Some candidate_link ->
                                       candidate_link == link
                                   | None -> false)
                             with
                             | Some parent -> parent.link <- None
                             | None -> ());
                            active_link := None;
                            link_open := false
                        | None -> ());
                       let link =
                         {
                           href = Option.value (attr "href" attrs) ~default:"";
                           title = attr "title" attrs;
                         }
                       in
                       frame.link <- Some link;
                       active_link := Some link;
                       link_open := true;
                       inline ~open_:true "[")
              | "img" ->
                  let alt =
                    escape_with
                      (Option.value (attr "alt" attrs) ~default:"")
                      [ '\\'; ']' ]
                  in
                  let close =
                    "]("
                    ^ destination (Option.value (attr "src" attrs) ~default:"")
                    ^ title_text (attr "title" attrs)
                    ^ ")"
                  in
                  let available =
                    content_bytes - !output_bytes
                    - String.length ("![" ^ close)
                  in
                  inline ~open_:true
                    ("![" ^ slice_bytes alt (max 0 available) ^ close)
              | "blockquote" ->
                  suspend_link frame;
                  block ();
                  incr quote_depth;
                  needs_quote_prefix := true
              | "ul" | "ol" ->
                  suspend_link frame;
                  let start =
                    match attr "start" attrs with
                    | Some value -> Option.value (parse_int_js value) ~default:1
                    | None -> 1
                  in
                  let list =
                    {
                      ordered = name = "ol";
                      next = start;
                      previous = !active_list;
                    }
                  in
                  frame.list <- Some list;
                  active_list := Some list;
                  block ()
              | "li" ->
                  block ();
                  (match (attr "value" attrs, !active_list) with
                   | Some value, Some list when list.ordered -> (
                       match parse_int_js value with
                       | Some parsed -> list.next <- parsed
                       | None -> ())
                   | _ -> ());
                  let marker =
                    match !active_list with
                    | Some list when list.ordered ->
                        let marker = string_of_int list.next ^ "." in
                        list.next <- list.next + 1;
                        marker
                    | _ -> "-"
                  in
                  let parent_indent =
                    match !active_item with
                    | Some item ->
                        String.sub item.indent 0
                          (min 24 (String.length item.indent))
                    | None -> ""
                  in
                  let prefix = parent_indent ^ marker ^ " " in
                  let item =
                    {
                      indent = String.make (String.length prefix) ' ';
                      previous = !active_item;
                    }
                  in
                  frame.item <- Some item;
                  active_item := Some item;
                  pending_indent := "";
                  inline prefix
              | "table" ->
                  suspend_link frame;
                  incr table_depth;
                  if !table_depth = 1 then begin
                    block ();
                    let table =
                      {
                        start = !chunk_count;
                        rows = ref [];
                        row = None;
                        caption = None;
                        fallback = false;
                        previous = !active_table;
                      }
                    in
                    frame.table <- Some table;
                    active_table := Some table
                  end
                  else pending_space := true
              | "tr" ->
                  if !table_depth <> 1 then pending_space := true
                  else
                    (match !active_table with
                     | Some table -> table.row <- Some (ref [])
                     | None -> ())
              | "th" | "td" ->
                  if !table_depth <> 1 then pending_space := true
                  else begin
                    if attr "colspan" attrs <> None
                       || attr "rowspan" attrs <> None
                    then
                      (match !active_table with
                       | Some table -> table.fallback <- true
                       | None -> ());
                    frame.cell_start <- Some !chunk_count;
                    active_cell := true
                  end
              | "caption" -> frame.caption_start <- Some !chunk_count
              | "dt" ->
                  block ();
                  inline "**"
              | "dd" -> inline "\n: "
              | _ -> ())
        end
      end
    in
    let on_text value =
      if !stopped then begin
        if !fallback_suppressed_depth = 0 && !fallback_omitted_depth = 0
        then text value
      end
      else
        match !stack with
        | top :: _ when top.suppressed -> ()
        | _ -> text value
    in
    let normalize_cell value =
      let value = trim_js (replace_ws_runs value " ") in
      let buf = Buffer.create (String.length value + 4) in
      String.iteri
        (fun i c ->
          if c = '|' && (i = 0 || value.[i - 1] <> '\\') then
            Buffer.add_char buf '\\';
          Buffer.add_char buf c)
        value;
      Buffer.contents buf
    in
    let on_close name =
      decr depth;
      if !stopped then begin
        if !fallback_omitted_depth > 0 && List.mem name markdown_omitted
        then decr fallback_omitted_depth;
        if !fallback_suppressed_depth > 0 && !depth < !fallback_suppressed_depth
        then fallback_suppressed_depth := 0
      end
      else
        match !stack with
        | [] -> ()
        | frame :: rest ->
            stack := rest;
            if not frame.suppressed then begin
              match frame.link_code with
              | Some link_code -> (
                  let link_matches =
                    match (frame.link, !active_link) with
                    | Some link, Some active -> link == active
                    | _ -> false
                  in
                  if (not link_matches) || not !link_open then begin
                    (match frame.resumed_code with
                     | Some resumed ->
                         Buffer.add_buffer resumed.text link_code.text
                     | None -> ());
                    active_code := frame.resumed_code;
                    if link_matches then active_link := None;
                    link_open := false
                  end
                  else begin
                    active_code := None;
                    finish_code link_code;
                    (match frame.link with
                     | Some link when !link_open -> close_link link
                     | _ -> ());
                    active_link := None;
                    link_open := false;
                    active_code := frame.resumed_code
                  end)
              | None -> (
                  match (!active_code, frame.code) with
                  | Some code, None when not code.inline -> ()
                  | _, Some code ->
                      active_code := None;
                      finish_code code;
                      (match frame.suspended_link with
                       | Some link -> active_link := Some link
                       | None -> ())
                  | _ -> (
                      match name with
                      | "summary" ->
                          (match !active_details with
                           | Some details -> details.summary <- false
                           | None -> ());
                          block ()
                      | "details" ->
                          active_details :=
                            (match frame.details with
                             | Some details -> details.previous
                             | None -> None);
                          block ()
                      | "dt" -> inline "**"
                      | "dd" -> block ()
                      | _ when inline_marker name <> None ->
                          let marker = Option.get (inline_marker name) in
                          let trailing_space = !pending_space in
                          pending_space := false;
                          (match frame.marker with
                           | Some frame_marker ->
                               active_marker := frame_marker.previous
                           | None -> ());
                          let removed =
                            match frame.marker with
                            | Some frame_marker
                              when frame_marker.block <> !block_count
                                   || !chunk_count = frame_marker.index + 1 ->
                                if
                                  frame_marker.index >= 0
                                  && frame_marker.index < !chunk_count
                                then
                                  !chunks.(frame_marker.index).text <- "";
                                pending_space :=
                                  trailing_space || frame_marker.leading_space;
                                true
                            | _ -> false
                          in
                          if not removed then begin
                            inline marker;
                            pending_space :=
                              trailing_space
                              ||
                              match frame.marker with
                              | Some frame_marker -> frame_marker.leading_space
                              | None -> false
                          end
                      | "a" -> (
                          match frame.link with
                          | Some link
                            when (match !active_link with
                                  | Some active -> active == link
                                  | None -> true) ->
                              active_link := Some link;
                              if !link_open || (!last <> "" && !last <> "\n")
                              then close_link link;
                              link_open := false;
                              active_link := None
                          | _ -> ())
                      | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" ->
                          block ();
                          (match frame.suspended_link with
                           | Some link -> active_link := Some link
                           | None -> ())
                      | _ when List.mem name markdown_blocks ->
                          block ();
                          (match frame.suspended_link with
                           | Some link -> active_link := Some link
                           | None -> ())
                      | "blockquote" ->
                          decr quote_depth;
                          block ();
                          (match frame.suspended_link with
                           | Some link -> active_link := Some link
                           | None -> ())
                      | "li" ->
                          active_item :=
                            (match frame.item with
                             | Some item -> item.previous
                             | None -> None);
                          block ()
                      | "ul" | "ol" ->
                          active_list :=
                            (match frame.list with
                             | Some list -> list.previous
                             | None -> None);
                          block ();
                          (match frame.suspended_link with
                           | Some link -> active_link := Some link
                           | None -> ())
                      | "th" | "td" when !table_depth = 1 ->
                          active_cell := false;
                          (match frame.cell_start with
                           | Some start ->
                               let value = normalize_cell (take start) in
                               (match !active_table with
                                | Some table -> (
                                    match table.row with
                                    | Some row -> row := !row @ [ value ]
                                    | None -> ())
                                | None -> ())
                           | None -> ())
                      | "tr" ->
                          if !table_depth = 1 then begin
                            (match !active_table with
                             | Some table -> (
                                 (match table.row with
                                  | Some row ->
                                      table.rows := !(table.rows) @ [ !row ]
                                  | None -> ());
                                 table.row <- None)
                             | None -> ());
                            pending_space := true
                          end
                      | "caption" -> (
                          match (frame.caption_start, !active_table) with
                          | Some start, Some table ->
                              table.caption <-
                                Some
                                  (trim_js
                                     (replace_ws_runs (take start) " "))
                          | _ -> ())
                      | "table" ->
                          decr table_depth;
                          if !table_depth = 0 then begin
                            let table = frame.table in
                            active_table :=
                              (match table with
                               | Some table -> table.previous
                               | None -> None);
                            (match table with
                             | Some table ->
                                 let loose =
                                   trim_js
                                     (replace_ws_runs (take table.start) " ")
                                 in
                                 let rows = !(table.rows) in
                                 let width =
                                   match rows with
                                   | first :: _ -> List.length first
                                   | [] -> 0
                                 in
                                 let rectangular =
                                   width > 0
                                   && List.for_all
                                        (fun row -> List.length row = width)
                                        rows
                                 in
                                 if loose <> "" then begin
                                   append loose;
                                   block ()
                                 end;
                                 (match table.caption with
                                  | Some caption when caption <> "" ->
                                      append caption;
                                      block ()
                                  | _ -> ());
                                 if (not table.fallback) && rectangular then begin
                                   let prefix =
                                     (if !quote_depth > 0 then quote_prefix ()
                                      else "")
                                     ^ !pending_indent
                                   in
                                   pending_indent := "";
                                   let separator =
                                     String.concat ""
                                       (List.init width (fun _ -> " --- |"))
                                   in
                                   (match rows with
                                    | first :: rest ->
                                        append
                                          (prefix ^ "| "
                                          ^ String.concat " | " first
                                          ^ " |\n" ^ prefix ^ "|" ^ separator);
                                        List.iter
                                          (fun row ->
                                            append
                                              ("\n" ^ prefix ^ "| "
                                              ^ String.concat " | " row
                                              ^ " |"))
                                          rest
                                    | [] -> ())
                                 end
                                 else
                                   List.iteri
                                     (fun index row ->
                                       if index > 0 then block ();
                                       append (String.concat " | " row))
                                     rows
                             | None -> ());
                            block ();
                            (match frame.suspended_link with
                             | Some link -> active_link := Some link
                             | None -> ())
                          end
                          else pending_space := true
                      | _ -> ()))
            end
    in
    List.iter
      (function
        | Open_tag (name, attrs, _) -> on_open name attrs
        | Close_tag name -> on_close name
        | Html_text value -> on_text value)
      (html_events html);
    (* Final normalization: raw code chunks pass through untouched;
       prose chunks get trailing-space and blank-line cleanup, with
       blank lines between quote levels filled to the shallower depth. *)
    let normalize_prose pending =
      let buf = Buffer.create (String.length pending) in
      let len = String.length pending in
      let rec go i =
        if i < len then
          let c = pending.[i] in
          if c = ' ' || c = '\t' then begin
            let rec run_end j =
              if j < len && (pending.[j] = ' ' || pending.[j] = '\t') then
                run_end (j + 1)
              else j
            in
            let j = run_end i in
            if j < len && pending.[j] = '\n' then begin
              if j - i >= 2 && pending.[i] = ' ' && pending.[i + 1] = ' '
              then Buffer.add_string buf "  \n"
              else Buffer.add_char buf '\n';
              go (j + 1)
            end
            else begin
              Buffer.add_substring buf pending i (j - i);
              go j
            end
          end
          else
            let rec run_end j =
              if j < len && pending.[j] <> ' ' && pending.[j] <> '\t' then
                run_end (j + 1)
              else j
            in
            let j = run_end i in
            Buffer.add_substring buf pending i (j - i);
            go j
      in
      go 0;
      let collapsed =
        let text = Buffer.contents buf in
        let buf = Buffer.create (String.length text) in
        let rec go i =
          if i < String.length text then
            if text.[i] = '\n' then begin
              let rec run_end j =
                if j < String.length text && text.[j] = '\n' then
                  run_end (j + 1)
                else j
              in
              let j = run_end i in
              Buffer.add_string buf
                (if j - i >= 3 then "\n\n" else String.sub text i (j - i));
              go j
            end
            else
              let rec run_end j =
                if j < String.length text && text.[j] <> '\n' then
                  run_end (j + 1)
                else j
              in
              let j = run_end i in
              Buffer.add_substring buf text i (j - i);
              go j
        in
        go 0;
        Buffer.contents buf
      in
      let quote_len line =
        let rec go i =
          if
            i + 1 < String.length line && line.[i] = '>' && line.[i + 1] = ' '
          then go (i + 2)
          else i
        in
        go 0
      in
      let lines = Array.of_list (String.split_on_char '\n' collapsed) in
      Array.mapi
        (fun index line ->
          if line <> "" then line
          else
            let before =
              if index > 0 then quote_len lines.(index - 1) else 0
            in
            let after =
              if index + 1 < Array.length lines then
                quote_len lines.(index + 1)
              else 0
            in
            if before = 0 || after = 0 || before = after then line
            else
              let depth = min before after / 2 in
              String.concat " " (List.init depth (fun _ -> ">")))
        lines
      |> Array.to_list |> String.concat "\n"
    in
    let normalized = Buffer.create 1024 in
    let pending = Buffer.create 1024 in
    let flush_pending () =
      if Buffer.length pending > 0 then begin
        Buffer.add_string normalized (normalize_prose (Buffer.contents pending));
        Buffer.clear pending
      end
    in
    for i = 0 to !chunk_count - 1 do
      let chunk = !chunks.(i) in
      if chunk.raw then begin
        flush_pending ();
        Buffer.add_string normalized chunk.text
      end
      else Buffer.add_string pending chunk.text
    done;
    flush_pending ();
    slice_bytes (trim_js (Buffer.contents normalized)) max_response_bytes

  let convert content content_type format =
    if not (contains_sub content_type "text/html")
    then content
    else
      match format with
      | Markdown -> convert_html_to_markdown content
      | Text -> extract_text_from_html content
      | Html -> content

  (* ---------- engine transport ---------- *)

  type response = {
    status : int;
    headers : (string * string) list;
    body : string;
    body_too_large : bool;
  }

  let header_value name headers =
    List.assoc_opt (String.lowercase_ascii name) headers

  type transport_error =
    | Message of string
    | Cloudflare_challenge
    | Timed_out

  let parse_response raw =
    let rec parse_block offset =
      match find_sub_from raw "\r\n\r\n" offset with
      | None -> None
      | Some header_end ->
          let header_text = String.sub raw offset (header_end - offset) in
          let lines = String.split_on_char '\n' header_text in
          (match lines with
           | [] -> None
           | status_line :: rest ->
               let status =
                 match String.split_on_char ' ' (trim status_line) with
                 | _ :: code :: _ -> int_of_string_opt code
                 | _ -> None
               in
               (match status with
                | None -> None
                | Some status ->
                    let headers =
                      List.filter_map
                        (fun line ->
                          match split_once (trim line) ":" with
                          | Some (name, value) ->
                              Some
                                ( String.lowercase_ascii (trim name),
                                  trim value )
                          | None -> None)
                        rest
                    in
                    let body_start = header_end + 4 in
                    if status = 100 then parse_block body_start
                    else
                      Some
                        {
                          status;
                          headers;
                          body =
                            String.sub raw body_start
                              (String.length raw - body_start);
                          body_too_large = false;
                        }))
    in
    parse_block 0

  (* Run the engine once. Raw output is capped a little above the
     response limit so an oversized body is detected without
     unbounded memory; the caller checks the declared length and
     the collected body. Redirects are manual (redirects:0 /
     --max-redirs 0) so every hop is permission-checked. *)
  let run_curl ~curl_path ~deadline ~url ~headers =
    let curl_argv _config =
      [ curl_path; "-q"; "-sS"; "-i"; "--max-redirs"; "0" ]
      @ List.concat_map (fun (name, value) -> [ "-H"; name ^ ": " ^ value ]) headers
      @ [ "--"; url ]
    in
    match
      Http_engine.request ~curl_path ~method_:"GET" ~url ~headers
        ~body:None ~redirects:0 ~curl_argv ~deadline
        ~cap:(max_response_bytes + (1024 * 1024))
        ()
    with
    | Error message -> Error (Message message)
    | Ok collected ->
        if collected.timed_out then Error Timed_out
        else
          match parse_response collected.raw with
          | Some response ->
              Ok { response with body_too_large = collected.too_large }
          | None ->
              let detail = trim collected.stderr in
              Error
                (Message
                   (if detail <> "" then detail
                    else
                      Printf.sprintf "curl exited with code %d"
                        (Http_engine.exit_code collected.status)))

  let redirect_statuses = [ 301; 302; 303; 307; 308 ]

  let rec fetch_chain ~curl_path ~deadline ~assert_not_denied ~input ~agent
      ~redirects url =
    match
      run_curl ~curl_path ~deadline ~url ~headers:(headers input.format agent)
    with
    | Error _ as error -> error
    | Ok response -> (
        match header_value "location" response.headers with
        | Some location when location <> "" && List.mem response.status redirect_statuses ->
            if redirects >= max_redirects then
              Error
                (Message
                   (Printf.sprintf "Too many redirects (more than %d)"
                      max_redirects))
            else
              let next = resolve_redirect ~current:url location in
              (match validate_url next with
               | Error message -> Error (Message message)
               | Ok () -> (
                   match assert_not_denied (redirect_request input next) with
                   | Error message -> Error (Message message)
                   | Ok () ->
                       fetch_chain ~curl_path ~deadline ~assert_not_denied
                         ~input ~agent ~redirects:(redirects + 1) next))
        | _ ->
            if response.status = 403
               && header_value "cf-mitigated" response.headers
                  = Some "challenge"
            then Error Cloudflare_challenge
            else if response.status < 200 || response.status >= 300 then
              Error
                (Message
                   (Printf.sprintf "StatusCode: non 2xx status code (%d GET %s)"
                      response.status url))
            else Ok response)

  (* webfetch.ts: Mime.essence(contentType) *)
  let mime_essence = Mime.essence

  let is_image_attachment mime =
    starts_with mime "image/" && mime <> "image/svg+xml"
    && mime <> "image/vnd.fastbidsheet"

  let is_textual = Mime.is_textual

  (* [authorize] is the original permission.assert for the requested URL;
     [assert_not_denied] is permission.assertNotDenied for each redirect
     target. Both return the model-facing denial message on refusal. *)
  let execute ?(curl_path = "curl") ~authorize ~assert_not_denied
      (input : input) =
    match input.timeout with
    | Some timeout
      when (not (Float.is_finite timeout)) || timeout <= 0.
           || timeout > max_timeout_seconds ->
        Error
          (Printf.sprintf
             "Invalid tool input: timeout must be greater than 0 and at \
              most %d"
             (int_of_float max_timeout_seconds))
    | _ -> (
        let url = normalize_url input.url in
        match validate_url url with
        | Error message -> Error message
        | Ok () -> (
            match authorize (permission_request input) with
            | Error message -> Error message
            | Ok () ->
                let timeout =
                  Option.value input.timeout ~default:default_timeout_seconds
                in
                let deadline = Unix.gettimeofday () +. timeout in
                let attempt agent =
                  fetch_chain ~curl_path ~deadline ~assert_not_denied ~input
                    ~agent ~redirects:0 url
                in
                let outcome =
                  match attempt user_agent with
                  | Error Cloudflare_challenge -> attempt "opencode"
                  | other -> other
                in
                (match outcome with
                 | Error Timed_out -> Error "Request timed out"
                 | Error Cloudflare_challenge ->
                     Error
                       (Printf.sprintf
                          "StatusCode: non 2xx status code (403 GET %s)" url)
                 | Error (Message message) -> Error message
                 | Ok response ->
                     let content_type =
                       Option.value
                         (header_value "content-type" response.headers)
                         ~default:""
                     in
                     let mime = mime_essence content_type in
                     if is_image_attachment mime then
                       Error
                         ("Unsupported fetched image content type: " ^ mime)
                     else if not (is_textual mime) then
                       Error
                         ("Unsupported fetched file content type: " ^ mime)
                     else
                                              if
                         response.body_too_large
                         || String.length response.body > max_response_bytes
                       then
                         Error
                           (Printf.sprintf
                              "Response too large (exceeds %d byte limit)"
                              max_response_bytes)
                       else
                         let output =
                           convert response.body content_type input.format
                         in
                         Ok
                           {
                             output = { content_type; output };
                             content = output;
                             metadata_content_type = content_type;
                           })))
end

(* ---------- websearch ---------- *)

module Websearch = struct
  let name = "websearch"
  let id = "opencode.tool.websearch"
  let no_results = "No search results found. Please try a different query."

  let description ?year () =
    let year =
      match year with
      | Some year -> year
      | None -> (Unix.localtime (Unix.time ())).Unix.tm_year + 1900
    in
    Printf.sprintf
      "Search the web using the user's selected search integration. Use \
       this for current information beyond knowledge cutoff.\n\n\
       The current year is %d. Use this year when searching for recent \
       information or current events."
      year

  type input = { query : string }

  let query_parameter = "Websearch query"

  type search_result = {
    url : string;
    title : string option;
    content : string option;
    published : float option; (* epoch milliseconds *)
  }

  type response = { provider_id : string; results : search_result list }

  type result = {
    output : search_result list;
    content : string;
    metadata_provider : string;
  }

  let permission_request (input : input) =
    {
      action = name;
      resources = [ input.query ];
      save = [ "*" ];
      metadata = [ ("query", input.query) ];
      metadata_json =
        Some (Json.Object [ ("query", Json.String input.query) ]);
    }

  type search_error =
    | Provider_required
    | Provider_not_found of string
    | Disabled
    | Request of {
        provider_id : string;
        status : int option;
        mcp_message : string option;
      }

  (* [Already_selected]: the consent lock's re-check found a
     selection another call just persisted, so nothing is asked
     and nothing is persisted over it; the search runs with the
     stored selection. *)
  type selection =
    | Random
    | Provider of string
    | Disable
    | Cancelled
    | Already_selected

  let hosted_payment_required =
    "OpenCode Web Search requires payment (HTTP 402). Check workspace \
     credits in Console \xe2\x86\x92 Settings \xe2\x86\x92 Billing or \
     choose another websearch.provider."

  let fallback_message (input : input) =
    "Unable to search the web for " ^ input.query

  let request_error_message (input : input) = function
    | Request { provider_id; status; mcp_message } -> (
        match mcp_message with
        | Some message -> "Web search failed: " ^ message
        | None -> (
            match status with
            | None -> fallback_message input
            | Some 402 when provider_id = "opencode" ->
                hosted_payment_required
            | Some 429 -> "Web search rate limited (HTTP 429)"
            | Some 401 -> "Web search authentication failed (HTTP 401)"
            | Some status ->
                Printf.sprintf "Web search request failed (HTTP %d)" status))
    | Provider_required | Provider_not_found _ | Disabled ->
        fallback_message input

  (* ISO-8601 UTC rendering of epoch milliseconds, as
     [new Date(ms).toISOString()] in the original. *)
  let iso_of_epoch_ms ms =
    let seconds = int_of_float (ms /. 1000.) in
    let millis = int_of_float ms - (seconds * 1000) in
    let days = seconds / 86400 and day_seconds = seconds mod 86400 in
    let days, day_seconds =
      if day_seconds < 0 then (days - 1, day_seconds + 86400)
      else (days, day_seconds)
    in
    (* Howard Hinnant's civil-from-days algorithm. *)
    let z = days + 719468 in
    let era = (if z >= 0 then z else z - 146096) / 146097 in
    let doe = z - (era * 146097) in
    let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
    let year = yoe + (era * 400) in
    let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
    let mp = ((5 * doy) + 2) / 153 in
    let day = doy - (((153 * mp) + 2) / 5) + 1 in
    let month = if mp < 10 then mp + 3 else mp - 9 in
    let year = if month <= 2 then year + 1 else year in
    Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" year month day
      (day_seconds / 3600)
      (day_seconds mod 3600 / 60)
      (day_seconds mod 60) millis

  let to_model_content results =
    if results = [] then no_results
    else
      results
      |> List.map (fun (hit : search_result) ->
             let title = Option.value hit.title ~default:hit.url in
             let published =
               match hit.published with
               | Some published when published <> 0. ->
                   "\nPublished: " ^ iso_of_epoch_ms published
               | Some _ | None -> ""
             in
             let content =
               match hit.content with
               | Some content when content <> "" -> "\n\n" ^ content
               | _ -> ""
             in
             Printf.sprintf "## [%s](%s)%s%s" title hit.url published content)
      |> String.concat "\n\n"

  type failure = {
    message : string;
    type_ : string;
    provider : string option;
  }

  (* [search] is the host WebSearch service query; [select_provider] is
     the consent form flow used when no provider is selected yet, and
     [persist_selection] records the choice. Progress per attempted
     provider is the host search's onProvider (websearch.ts).
     Every non-request failure (cancelled consent, no provider, an
     invalid choose answer, disabled) settles with the fallback
     wording, as the leaf's mapError sends anything that is not a
     WebSearch.RequestError there; a request failure carries the
     provider as error metadata. *)
  let execute_full ~authorize
      ~(search :
         ?provider_id:string ->
         query:string ->
         unit ->
         (response, search_error) Stdlib.result) ?select_provider
      ?persist_selection (input : input) =
    let fallback =
      { message = fallback_message input; type_ = "unknown"; provider = None }
    in
    match authorize (permission_request input) with
    | Error message ->
        Error { message; type_ = "permission.rejected"; provider = None }
    | Ok () ->
        let run provider_id =
          match search ?provider_id ~query:input.query () with
          | Ok (response : response) ->
              Ok
                {
                  output = response.results;
                  content = to_model_content response.results;
                  metadata_provider = response.provider_id;
                }
          | Error (Request { provider_id; _ } as error) ->
              Error
                {
                  message = request_error_message input error;
                  type_ = "tool.execution";
                  provider = Some provider_id;
                }
          | Error _ -> Error fallback
        in
        (match search ~query:input.query () with
         | Ok (response : response) ->
             Ok
               {
                 output = response.results;
                 content = to_model_content response.results;
                 metadata_provider = response.provider_id;
               }
         | Error (Request { provider_id; _ } as error) ->
             Error
               {
                 message = request_error_message input error;
                 type_ = "tool.execution";
                 provider = Some provider_id;
               }
         | Error (Disabled | Provider_not_found _) -> Error fallback
         | Error Provider_required -> (
             match select_provider with
             | None -> Error fallback
             | Some select -> (
                 match select () with
                 | Error _ | Ok Cancelled -> Error fallback
                 | Ok Already_selected -> run None
                 | Ok Disable ->
                     (match persist_selection with
                      | Some persist -> persist Disable
                      | None -> ());
                     Error fallback
                 | Ok ((Random | Provider _) as selection) ->
                     (match persist_selection with
                      | Some persist -> persist selection
                      | None -> ());
                     let provider_id =
                       match selection with
                       | Provider provider_id -> Some provider_id
                       | _ -> None
                     in
                     run provider_id)))

  let execute ~authorize ~search ?select_provider ?persist_selection input =
    execute_full ~authorize ~search ?select_provider ?persist_selection input
    |> Result.map_error (fun failure -> failure.message)
end
