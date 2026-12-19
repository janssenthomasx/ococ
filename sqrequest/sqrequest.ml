(* sqrequest — standalone request program replacing the Bun fetch host.
   Two modes, both speaking the frame contracts in lib/sqrequest.ml
   (aligned with the resident Bun fetch host, gap29-bunhost):

   - Host mode (no arguments): resident, multiplexed, one thread
     per request.
       stdin:  {"id":N,"url":..,"method":..,"headers":{..},
                "body_len":M}\n<M raw body bytes>
               {"id":N,"cancel":true}\n
       stdout: {"id":N,"type":"head","status":S,"statusText":..,
                "headers":[[k,v],..]}\n
               {"id":N,"type":"chunk","len":M}\n<M raw bytes>
               {"id":N,"type":"end"}\n
               {"id":N,"type":"error","message":..,"code":..}\n
     A cancelled request emits no end/error frame, like the Bun
     host aborting its fetch.
   - One-shot mode (--curl-compat): one meta JSON line
     {"url":..,"method":..,"headers":{..}} + raw body to EOF on
     stdin; "HTTP/1.1 <status> <text>\r\n" + headers + "\r\n" +
     body streamed on stdout; stderr + exit 1 on transport error.

   Fetch semantics reproduced from the Bun host: redirects followed
   (301/302/303 -> GET, 307/308 preserve, max 20; credential
   headers stripped on cross-origin hops), response body
   dechunked AND decompressed here (fetch decompresses
   transparently; the caller transport never sees encoded bytes,
   while content-encoding/content-length headers are retained
   verbatim, as Bun retains them). Bodies stream in bounded
   chunks end to end; nothing buffers a whole response, keeping
   RSS flat for low-spec machines (red line: total RSS < 1G).

   Decompression: gzip/deflate is a pure-OCaml streaming inflate
   below (no library dependency). br/zstd go through dlopen of
   the system libbrotlidec.so.1 / libzstd.so.1 in sq_stubs.c,
   loaded only when a server actually sends those encodings, so
   the binary still starts on a minimal glibc 2.31 system without
   them (and fails that one request loudly if they are absent).
   We advertise Bun's exact Accept-Encoding, so all four must be
   decodable.

   Plain HTTP/1.1 is implemented here. HTTPS goes through [Sq_tls]:
   pure-OCaml TLS 1.3 (TLS 1.2 ECDHE+AEAD fallback) with Bun's
   ClientHello shape, using bear's
   ocaml-sci components vendored beside this file. SA is reserved
   for crypto/ASM hot paths only if profiling shows a need. *)

module Tls = Sq_tls

(* dlopen-based brotli/zstd streaming decode (sq_stubs.c):
   [decode_dl kind read write] pulls compressed bytes through
   [read] (fills the buffer, returns count, 0 = EOF) and pushes
   decompressed chunks through [write]. *)
external decode_dl :
  string -> (Bytes.t -> int) -> (string -> unit) -> unit
  = "sq_decode_dl"

exception Cancelled

(* ---------- minimal JSON (meta lines, order-preserving) ---------- *)

type json =
  | JStr of string
  | JNum of int
  | JBool of bool
  | JObj of (string * json) list
  | JArr of json list
  | JOther

let parse_json s =
  let n = String.length s in
  let pos = ref 0 in
  let peek () = if !pos < n then s.[!pos] else '\000' in
  let skip_ws () =
    while !pos < n && (s.[!pos] = ' ' || s.[!pos] = '\t') do
      incr pos
    done
  in
  let parse_string () =
    incr pos;
    let buf = Buffer.create 64 in
    let rec loop () =
      if !pos >= n then ()
      else
        match s.[!pos] with
        | '"' -> incr pos
        | '\\' ->
            incr pos;
            if !pos < n then begin
              (match s.[!pos] with
               | 'n' -> Buffer.add_char buf '\n'
               | 'r' -> Buffer.add_char buf '\r'
               | 't' -> Buffer.add_char buf '\t'
               | 'b' -> Buffer.add_char buf '\b'
               | 'f' -> Buffer.add_char buf '\012'
               | 'u' when !pos + 4 < n ->
                   let hex = String.sub s (!pos + 1) 4 in
                   pos := !pos + 4;
                   (match int_of_string_opt ("0x" ^ hex) with
                    | Some cp when cp < 0x80 ->
                        Buffer.add_char buf (Char.chr cp)
                    | Some cp ->
                        if cp < 0x800 then begin
                          Buffer.add_char buf
                            (Char.chr (0xC0 lor (cp lsr 6)));
                          Buffer.add_char buf
                            (Char.chr (0x80 lor (cp land 0x3F)))
                        end
                        else begin
                          Buffer.add_char buf
                            (Char.chr (0xE0 lor (cp lsr 12)));
                          Buffer.add_char buf
                            (Char.chr
                               (0x80 lor ((cp lsr 6) land 0x3F)));
                          Buffer.add_char buf
                            (Char.chr (0x80 lor (cp land 0x3F)))
                        end
                    | None -> ())
               | c -> Buffer.add_char buf c);
              incr pos;
              loop ()
            end
        | c ->
            Buffer.add_char buf c;
            incr pos;
            loop ()
    in
    loop ();
    Buffer.contents buf
  in
  let rec parse_value () =
    skip_ws ();
    match peek () with
    | '"' -> JStr (parse_string ())
    | '{' ->
        incr pos;
        let rec fields acc =
          skip_ws ();
          if peek () = '}' then begin
            incr pos;
            List.rev acc
          end
          else begin
            skip_ws ();
            let key = parse_string () in
            skip_ws ();
            if peek () = ':' then incr pos;
            let value = parse_value () in
            skip_ws ();
            if peek () = ',' then incr pos;
            fields ((key, value) :: acc)
          end
        in
        JObj (fields [])
    | '[' ->
        incr pos;
        let rec items acc =
          skip_ws ();
          if peek () = ']' then begin
            incr pos;
            List.rev acc
          end
          else begin
            let value = parse_value () in
            skip_ws ();
            if peek () = ',' then incr pos;
            items (value :: acc)
          end
        in
        JArr (items [])
    | 't' ->
        pos := min n (!pos + 4);
        JBool true
    | 'f' ->
        pos := min n (!pos + 5);
        JBool false
    | '-' | '0' .. '9' ->
        let start = !pos in
        while
          !pos < n
          && (match s.[!pos] with
              | '0' .. '9' | '-' | '+' | '.' | 'e' | 'E' -> true
              | _ -> false)
        do
          incr pos
        done;
        JNum
          (int_of_string_opt (String.sub s start (!pos - start))
           |> Option.value ~default:0)
    | _ ->
        while
          !pos < n
          && (match s.[!pos] with ',' | '}' | ']' -> false | _ -> true)
        do
          incr pos
        done;
        JOther
  in
  parse_value ()

let json_field obj name =
  match obj with
  | JObj fields -> List.assoc_opt name fields
  | _ -> None

let json_string_field obj name =
  match json_field obj name with Some (JStr v) -> Some v | _ -> None

let json_int_field obj name =
  match json_field obj name with Some (JNum v) -> Some v | _ -> None

let json_bool_field obj name =
  match json_field obj name with Some (JBool v) -> v | _ -> false

let json_headers obj =
  match json_field obj "headers" with
  | Some (JObj hs) ->
      List.filter_map
        (fun (k, v) -> match v with JStr v -> Some (k, v) | _ -> None)
        hs
  | Some (JArr pairs) ->
      (* [[name,value],...] preserves duplicate headers (generic
         HTTP callers); object form is the provider shape. *)
      List.filter_map
        (function
          | JArr [ JStr k; JStr v ] -> Some (k, v) | _ -> None)
        pairs
  | _ -> []

let json_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

(* ---------- URL ---------- *)

type url = {
  scheme : string;
  host : string;
  port : int;
  path : string;
  host_header : string;
  (* raw userinfo (percent-encoded), if the URL carried one:
     target URLs become a Basic Authorization header (Bun
     fetch), proxy URLs a Proxy-Authorization header *)
  userinfo : string option;
}

let parse_url s =
  let find_sub sub start =
    let ls = String.length sub and ln = String.length s in
    let rec go i =
      if i + ls > ln then None
      else if String.sub s i ls = sub then Some i
      else go (i + 1)
    in
    go start
  in
  match find_sub "://" 0 with
  | None -> Error ("sqrequest: bad url " ^ s)
  | Some i ->
      let scheme = String.lowercase_ascii (String.sub s 0 i) in
      let rest = String.sub s (i + 3) (String.length s - i - 3) in
      (* fragment is never sent; ?query without a path is /?query *)
      let rest =
        match String.index_opt rest '#' with
        | Some j -> String.sub rest 0 j
        | None -> rest
      in
      let authority, path =
        let cut =
          [ String.index_opt rest '/'; String.index_opt rest '?' ]
          |> List.filter_map (fun x -> x)
          |> List.fold_left
               (fun acc j ->
                 match acc with
                 | None -> Some j
                 | Some a -> Some (min a j))
               None
        in
        match cut with
        | Some j ->
            let p = String.sub rest j (String.length rest - j) in
            ( String.sub rest 0 j,
              if p <> "" && p.[0] = '?' then "/" ^ p else p )
        | None -> (rest, "/")
      in
      let userinfo, authority =
        match String.rindex_opt authority '@' with
        | Some j ->
            ( Some (String.sub authority 0 j),
              String.sub authority (j + 1)
                (String.length authority - j - 1) )
        | None -> (None, authority)
      in
      let default_port = if scheme = "https" || scheme = "wss" then 443 else 80 in
      let host, port =
        if String.length authority > 0 && authority.[0] = '[' then
          match String.index_opt authority ']' with
          | Some j ->
              let host = String.sub authority 1 (j - 1) in
              let port =
                if j + 1 < String.length authority && authority.[j + 1] = ':'
                then
                  int_of_string_opt
                    (String.sub authority (j + 2)
                       (String.length authority - j - 2))
                  |> Option.value ~default:default_port
                else default_port
              in
              (host, port)
          | None -> (authority, default_port)
        else
          match String.rindex_opt authority ':' with
          | Some j -> (
              match
                int_of_string_opt
                  (String.sub authority (j + 1)
                     (String.length authority - j - 1))
              with
              | Some p -> (String.sub authority 0 j, p)
              | None -> (authority, default_port))
          | None -> (authority, default_port)
      in
      if host = "" then Error ("sqrequest: bad url " ^ s)
      else
        Ok
          {
            scheme;
            host;
            port;
            path;
            host_header =
              (if port = default_port then
                 if String.contains host ':' then "[" ^ host ^ "]" else host
               else authority);
            userinfo;
          }

(* ---------- transport channel ---------- *)

type channel = {
  read : Bytes.t -> int -> int -> int;
  write_all : string -> unit;
  close : unit -> unit;
  shutdown : unit -> unit;
  set_read_timeout : float -> unit;
}

let connect_plain ~host ~port =
  let addrs =
    try
      Unix.getaddrinfo host (string_of_int port)
        [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
    with Unix.Unix_error _ ->
      failwith ("ENOTFOUND: sqrequest: cannot resolve " ^ host)
  in
  if addrs = [] then
    failwith ("ENOTFOUND: sqrequest: cannot resolve " ^ host);
  (* Happy-Eyeballs race + bounded budget, and a phase read/write
     timeout so a silent peer (proxy CONNECT, response head)
     cannot block forever; see Sq_tls.race_connect. *)
  let fd = Tls.race_connect ~host addrs in
  Tls.set_fd_timeouts fd (Tls.phase_timeout_s ());
  let closed = ref false in
  {
    read = (fun buf off len -> Unix.read fd buf off len);
    write_all =
      (fun s ->
        let b = Bytes.unsafe_of_string s in
        let rec go off =
          if off < Bytes.length b then
            go (off + Unix.write fd b off (Bytes.length b - off))
        in
        go 0);
    close =
      (fun () ->
        if not !closed then begin
          closed := true;
          try Unix.close fd with _ -> ()
        end);
    shutdown =
      (fun () -> try Unix.shutdown fd Unix.SHUTDOWN_ALL with _ -> ());
    set_read_timeout = (fun secs -> Tls.set_fd_timeouts fd secs);
  }

let channel_of_tls c =
  {
    read = c.Tls.read;
    write_all = c.Tls.write_all;
    close = c.Tls.close;
    shutdown = c.Tls.close;
    set_read_timeout = c.Tls.set_read_timeout;
  }

let connect url =
  if url.scheme = "https" || url.scheme = "wss" then
    match Tls.connect ~host:url.host ~port:url.port with
    | Ok c -> Ok (channel_of_tls c)
    | Error e -> Error e
  else if url.scheme = "http" || url.scheme = "ws" then
    Ok (connect_plain ~host:url.host ~port:url.port)
  else Error ("sqrequest: unsupported scheme " ^ url.scheme)

(* Bun fetch header shape, measured against Bun 1.4.4 with a
   recording server (2026-12-17, docs/SQDEBUG.md). Caller headers
   are NOT sent in caller order: Bun canonicalizes known header
   names to the casing below, merges case-insensitive duplicates
   with ", ", and sorts by the emitted name byte-wise (so
   Title-Case known headers precede lowercase custom ones).
   set-cookie is emitted after the sorted block. Synthesized
   headers follow in Connection/User-Agent/Accept/Host/
   Accept-Encoding/Content-Length order, each only when the
   caller did not supply it — in particular a caller User-Agent
   (opencode/latest/2.5.1/opencode) is kept and Bun's own UA is
   not sent. Content-Length always reflects the actual body. *)
let bun_canonical_headers =
  [ ("accept", "Accept"); ("accept-charset", "Accept-Charset");
    ("accept-encoding", "Accept-Encoding");
    ("accept-language", "Accept-Language");
    ("accept-ranges", "Accept-Ranges");
    ("access-control-allow-origin", "Access-Control-Allow-Origin");
    ("access-control-request-headers",
     "Access-Control-Request-Headers");
    ("access-control-request-method",
     "Access-Control-Request-Method");
    ("age", "Age"); ("authorization", "Authorization");
    ("cache-control", "Cache-Control");
    ("connection", "Connection");
    ("content-disposition", "Content-Disposition");
    ("content-encoding", "Content-Encoding");
    ("content-language", "Content-Language");
    ("content-length", "Content-Length");
    ("content-location", "Content-Location");
    ("content-range", "Content-Range");
    ("content-security-policy", "Content-Security-Policy");
    ("content-type", "Content-Type"); ("cookie", "Cookie");
    ("dnt", "DNT"); ("date", "Date"); ("etag", "ETag");
    ("expect", "Expect"); ("expires", "Expires");
    ("host", "Host"); ("if-match", "If-Match");
    ("if-modified-since", "If-Modified-Since");
    ("if-none-match", "If-None-Match"); ("if-range", "If-Range");
    ("if-unmodified-since", "If-Unmodified-Since");
    ("keep-alive", "Keep-Alive");
    ("last-modified", "Last-Modified"); ("link", "Link");
    ("location", "Location"); ("origin", "Origin");
    ("pragma", "Pragma");
    ("proxy-authorization", "Proxy-Authorization");
    ("range", "Range"); ("referer", "Referer");
    ("sec-fetch-dest", "Sec-Fetch-Dest");
    ("sec-fetch-mode", "Sec-Fetch-Mode");
    ("strict-transport-security", "Strict-Transport-Security");
    ("te", "TE"); ("trailer", "Trailer");
    ("upgrade", "Upgrade");
    ("upgrade-insecure-requests", "Upgrade-Insecure-Requests");
    ("user-agent", "User-Agent"); ("vary", "Vary");
    ("via", "Via") ]

let build_request ~meth ~url ~target ~headers ~body =
  (* merge duplicates case-insensitively, first casing wins for
     unknown names, canonical casing for known ones *)
  let merged = ref [] in
  List.iter
    (fun (k, v) ->
       let lower = String.lowercase_ascii k in
       (* content-length is re-emitted from the actual body;
          transfer-encoding is a forbidden header Bun drops *)
       if lower <> "content-length" && lower <> "transfer-encoding"
       then
         match
           List.find_opt (fun (l, _, _) -> l = lower) !merged
         with
         | Some _ ->
             merged :=
               List.map
                 (fun (l, n, vs) ->
                    if l = lower then (l, n, vs @ [ v ])
                    else (l, n, vs))
                 !merged
         | None ->
             let name =
               match List.assoc_opt lower bun_canonical_headers with
               | Some canonical -> canonical
               | None -> k
             in
             merged := !merged @ [ (lower, name, [ v ]) ])
    headers;
  let has lower =
    List.exists (fun (l, _, _) -> l = lower) !merged
  in
  let sorted, set_cookie =
    List.partition (fun (l, _, _) -> l <> "set-cookie") !merged
  in
  let sorted =
    List.sort
      (fun (_, a, _) (_, b, _) -> String.compare a b)
      sorted
  in
  let buf = Buffer.create (1024 + String.length body) in
  Buffer.add_string buf meth;
  Buffer.add_char buf ' ';
  Buffer.add_string buf target;
  Buffer.add_string buf " HTTP/1.1\r\n";
  let emit name value =
    Buffer.add_string buf name;
    Buffer.add_string buf ": ";
    Buffer.add_string buf value;
    Buffer.add_string buf "\r\n"
  in
  List.iter
    (fun (_, name, values) -> emit name (String.concat ", " values))
    (sorted @ set_cookie);
  if not (has "connection") then emit "Connection" "keep-alive";
  if not (has "user-agent") then emit "User-Agent" "Bun/1.4.4";
  if not (has "accept") then emit "Accept" "*/*";
  if not (has "host") then emit "Host" url.host_header;
  if not (has "accept-encoding") then
    emit "Accept-Encoding" "gzip, deflate, br, zstd";
  if meth <> "GET" && meth <> "HEAD" then
    emit "Content-Length" (string_of_int (String.length body));
  Buffer.add_string buf "\r\n";
  if meth <> "GET" && meth <> "HEAD" then Buffer.add_string buf body;
  Buffer.contents buf

(* ---------- buffered reader over a channel ---------- *)

type reader = {
  ch : channel;
  buf : Bytes.t;
  mutable start : int;
  mutable len : int;
  mutable eof : bool;
}

let make_reader ch =
  { ch; buf = Bytes.create 65536; start = 0; len = 0; eof = false }

let fill r =
  if r.eof then 0
  else begin
    if r.start > 0 then begin
      Bytes.blit r.buf r.start r.buf 0 r.len;
      r.start <- 0
    end;
    if r.len = Bytes.length r.buf then r.len
    else begin
      let n = r.ch.read r.buf r.len (Bytes.length r.buf - r.len) in
      if n = 0 then r.eof <- true;
      r.len <- r.len + n;
      n
    end
  end

(* Read up to [len] bytes into [out] at [off]; 0 at EOF. Drains the
   internal buffer first, then reads straight into the caller's
   buffer so streaming never copies through a second staging area. *)
let reader_read r out off len =
  if len = 0 then 0
  else if r.len > 0 then begin
    let take = min len r.len in
    Bytes.blit r.buf r.start out off take;
    r.start <- r.start + take;
    r.len <- r.len - take;
    if r.len = 0 then r.start <- 0;
    take
  end
  else if r.eof then 0
  else begin
    let n = r.ch.read out off len in
    if n = 0 then r.eof <- true;
    n
  end

let read_head r =
  let acc = Buffer.create 4096 in
  let rec go () =
    let s = Bytes.sub_string r.buf r.start r.len in
    let rec find i =
      if i + 4 > String.length s then None
      else if String.sub s i 4 = "\r\n\r\n" then Some i
      else find (i + 1)
    in
    match find 0 with
    | Some i ->
        Buffer.add_substring acc s 0 i;
        r.start <- r.start + i + 4;
        r.len <- r.len - i - 4;
        if r.len = 0 then r.start <- 0;
        Buffer.contents acc
    | None ->
        let keep = min 3 r.len in
        Buffer.add_substring acc s 0 (r.len - keep);
        r.start <- r.start + (r.len - keep);
        r.len <- keep;
        if Buffer.length acc > 262144 then
          failwith "sqrequest: response headers too large";
        if fill r = 0 then begin
          (* EOF before the header terminator: a truncated head is
             a transport error, not a response. An entirely empty
             reply keeps returning "" for the caller's message. *)
          if Buffer.length acc = 0 && r.len = 0 then ""
          else failwith "sqrequest: truncated response headers"
        end
        else go ()
  in
  go ()

let read_line r =
  let acc = Buffer.create 128 in
  let rec go () =
    let s = Bytes.sub_string r.buf r.start r.len in
    match String.index_opt s '\n' with
    | Some i ->
        Buffer.add_substring acc s 0 i;
        r.start <- r.start + i + 1;
        r.len <- r.len - i - 1;
        if r.len = 0 then r.start <- 0;
        let line = Buffer.contents acc in
        let l = String.length line in
        if l > 0 && line.[l - 1] = '\r' then String.sub line 0 (l - 1)
        else line
    | None ->
        Buffer.add_string acc s;
        r.start <- 0;
        r.len <- 0;
        if fill r = 0 then Buffer.contents acc else go ()
  in
  go ()

let parse_head head =
  match String.split_on_char '\n' head with
  | [] -> failwith "sqrequest: missing response status line"
  | status_line :: lines ->
      let strip_cr s =
        let l = String.length s in
        if l > 0 && s.[l - 1] = '\r' then String.sub s 0 (l - 1) else s
      in
      let parts = String.split_on_char ' ' (strip_cr status_line) in
      let status, text =
        match parts with
        | version :: code :: rest
          when String.length version >= 8
               && String.sub version 0 5 = "HTTP/"
               && String.length code = 3
               && code.[0] >= '1' && code.[0] <= '5'
               && code.[1] >= '0' && code.[1] <= '9'
               && code.[2] >= '0' && code.[2] <= '9' ->
            (int_of_string code, String.concat " " rest)
        | _ ->
            failwith
              ("sqrequest: invalid response status line: "
              ^ strip_cr status_line)
      in
      let headers =
        List.filter_map
          (fun line ->
            let line = strip_cr line in
            match String.index_opt line ':' with
            | Some i ->
                let k = String.sub line 0 i in
                let v =
                  String.sub line (i + 1) (String.length line - i - 1)
                  |> String.trim
                in
                Some (String.lowercase_ascii k, v)
            | None -> None)
          lines
      in
      (status, text, headers)

(* ---------- proxy environment (Bun fetch semantics) ---------- *)

(* Bun fetch reads HTTP_PROXY / HTTPS_PROXY / ALL_PROXY (upper or
   lower case) on every fetch, ALL_PROXY as fallback when the
   scheme variable is unset; a value naming another kind of
   proxy (socks5://...) is ignored. no_proxy lists bypass hosts,
   NO_PROXY is read when no_proxy is unset or empty. Entries are
   comma/whitespace separated: *, example.com / .example.com /
   *.example.com (host + subdomains), IPs, CIDR blocks, and any
   of those with :port. WebSocket mode does not use the proxy
   environment (Bun applies it to fetch only), so this is wired
   into [perform] only, re-resolved on every redirect hop. *)

let base64_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b =
        if i + 1 < String.length s then Char.code s.[i + 1] else 0
      in
      let c =
        if i + 2 < String.length s then Char.code s.[i + 2] else 0
      in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < String.length s then
           alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < String.length s then alphabet.[c land 63]
         else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let percent_decode s =
  let hex c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  in
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then begin
      if
        s.[i] = '%' && i + 2 < String.length s
        && hex s.[i + 1] >= 0 && hex s.[i + 2] >= 0
      then begin
        Buffer.add_char buf
          (Char.chr ((hex s.[i + 1] lsl 4) lor hex s.[i + 2]));
        go (i + 3)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    end
  in
  go 0;
  Buffer.contents buf

(* Basic credentials from a URL userinfo, percent-decoded.
   [None] when the URL carried no userinfo. *)
let basic_auth_of_userinfo = function
  | None -> None
  | Some ui ->
      let decoded = percent_decode ui in
      let pair =
        if String.contains decoded ':' then decoded
        else decoded ^ ":"
      in
      Some ("Basic " ^ base64_encode pair)

let env_first_nonempty names =
  List.find_map
    (fun name ->
      match Sys.getenv_opt name with
      | Some v when String.trim v <> "" -> Some (String.trim v)
      | _ -> None)
    names

let parse_ipv4 s =
  match String.split_on_char '.' s with
  | [ a; b; c; d ] ->
      let part x =
        if
          x <> ""
          && String.for_all (fun ch -> ch >= '0' && ch <= '9') x
        then
          match int_of_string_opt x with
          | Some n when n <= 255 -> Some n
          | _ -> None
        else None
      in
      (match (part a, part b, part c, part d) with
       | Some a, Some b, Some c, Some d -> Some [ a; b; c; d ]
       | _ -> None)
  | _ -> None

let parse_ipv6 s =
  let group g =
    if
      g <> "" && String.length g <= 4
      && String.for_all
           (fun ch ->
             (ch >= '0' && ch <= '9')
             || (ch >= 'a' && ch <= 'f')
             || (ch >= 'A' && ch <= 'F'))
           g
    then int_of_string_opt ("0x" ^ g)
    else None
  in
  let split_dc s =
    let n = String.length s in
    let rec find i =
      if i + 1 >= n then None
      else if s.[i] = ':' && s.[i + 1] = ':' then Some i
      else find (i + 1)
    in
    match find 0 with
    | None -> None
    | Some i ->
        Some (String.sub s 0 i, String.sub s (i + 2) (n - i - 2))
  in
  let groups_of part =
    if part = "" then Some []
    else
      let parts = String.split_on_char ':' part in
      let head_parts, tail_words =
        match List.rev parts with
        | last :: rest when String.contains last '.' -> (
            match parse_ipv4 last with
            | Some [ a; b; c; d ] ->
                (List.rev rest, [ (a lsl 8) lor b; (c lsl 8) lor d ])
            | _ -> (parts, []))
        | _ -> (parts, [])
      in
      if tail_words = [] && List.exists (fun x -> String.contains x '.') parts
      then None
      else
        match
          List.fold_right
            (fun g acc ->
              match (group g, acc) with
              | Some v, Some vs -> Some (v :: vs)
              | _ -> None)
            head_parts (Some [])
        with
        | Some ws -> Some (ws @ tail_words)
        | None -> None
  in
  let words =
    match split_dc s with
    | Some (left, right) -> (
        match (groups_of left, groups_of right) with
        | Some l, Some r when List.length l + List.length r <= 8 ->
            Some
              (l
               @ List.init (8 - List.length l - List.length r)
                   (fun _ -> 0)
               @ r)
        | _ -> None)
    | None -> (
        match groups_of s with
        | Some ws when List.length ws = 8 -> Some ws
        | _ -> None)
  in
  match words with
  | None -> None
  | Some ws ->
      Some
        (List.concat_map (fun w -> [ w lsr 8; w land 0xff ]) ws)

let parse_ip s =
  match parse_ipv4 s with
  | Some _ as v -> v
  | None -> parse_ipv6 s

let ip_in_cidr ip network prefix_len =
  if List.length ip <> List.length network then false
  else if prefix_len < 0 || prefix_len > List.length ip * 8 then
    false
  else begin
    let rec go i ip network =
      match (ip, network) with
      | [], [] -> true
      | a :: ip', b :: network' ->
          let bits = prefix_len - (i * 8) in
          if bits <= 0 then true
          else if bits >= 8 then a = b && go (i + 1) ip' network'
          else
            let mask = (0xff lsl (8 - bits)) land 0xff in
            a land mask = b land mask
      | _ -> false
    in
    go 0 ip network
  end

let strip_trailing_dot s =
  let n = String.length s in
  if n > 1 && s.[n - 1] = '.' then String.sub s 0 (n - 1) else s

let no_proxy_matches url =
  match env_first_nonempty [ "no_proxy"; "NO_PROXY" ] with
  | None -> false
  | Some value ->
      let host = strip_trailing_dot (String.lowercase_ascii url.host) in
      let entries =
        value
        |> String.map (fun c ->
               if c = ',' || c = ' ' || c = '\t' then '\n' else c)
        |> String.split_on_char '\n'
        |> List.map String.trim
        |> List.filter (fun e -> e <> "")
      in
      List.exists
        (fun raw_entry ->
          let entry = String.lowercase_ascii raw_entry in
          if entry = "*" then true
          else begin
            (* tolerate a scheme prefix on an entry *)
            let entry =
              match String.index_opt entry '/' with
              | Some i
                when i + 2 < String.length entry
                     && entry.[i + 1] = '/' && entry.[i + 2] = '/' ->
                  String.sub entry (i + 3)
                    (String.length entry - i - 3)
              | _ -> entry
            in
            (* CIDR entry, optionally the whole entry *)
            let cidr =
              match String.rindex_opt entry '/' with
              | Some i -> (
                  let net = String.sub entry 0 i in
                  let bits =
                    String.sub entry (i + 1)
                      (String.length entry - i - 1)
                  in
                  match (parse_ip net, int_of_string_opt bits) with
                  | Some network, Some prefix_len ->
                      Some (network, prefix_len)
                  | _ -> None)
              | None -> None
            in
            match cidr with
            | Some (network, prefix_len) -> (
                match parse_ip host with
                | Some ip -> ip_in_cidr ip network prefix_len
                | None -> false)
            | None ->
                let entry_host, entry_port =
                  if
                    String.length entry > 0 && entry.[0] = '['
                  then
                    match String.index_opt entry ']' with
                    | Some j ->
                        let h = String.sub entry 1 (j - 1) in
                        let p =
                          if
                            j + 2 < String.length entry
                            && entry.[j + 1] = ':'
                          then
                            int_of_string_opt
                              (String.sub entry (j + 2)
                                 (String.length entry - j - 2))
                          else None
                        in
                        (h, p)
                    | None -> (entry, None)
                  else
                    match String.split_on_char ':' entry with
                    | [ h; p ] -> (
                        match int_of_string_opt p with
                        | Some port -> (h, Some port)
                        | None -> (entry, None))
                    | _ -> (entry, None)
                in
                if
                  match entry_port with
                  | Some p -> p <> url.port
                  | None -> false
                then false
                else begin
                  let entry_host =
                    let h = strip_trailing_dot entry_host in
                    if
                      String.length h >= 2
                      && String.sub h 0 2 = "*."
                    then String.sub h 2 (String.length h - 2)
                    else if String.length h > 0 && h.[0] = '.' then
                      String.sub h 1 (String.length h - 1)
                    else h
                  in
                  match (parse_ip entry_host, parse_ip host) with
                  | Some a, Some b -> a = b
                  | Some _, None -> false
                  | None, _ ->
                      host = entry_host
                      || (String.length host
                          > String.length entry_host
                          && String.sub host
                               (String.length host
                                - String.length entry_host
                                - 1)
                               (String.length entry_host + 1)
                             = "." ^ entry_host)
                end
          end)
        entries

type proxy = { proxy_url : url; proxy_auth : string option }

let proxy_for url =
  if url.scheme <> "http" && url.scheme <> "https" then None
  else if no_proxy_matches url then None
  else
    let specific =
      if url.scheme = "https" then [ "https_proxy"; "HTTPS_PROXY" ]
      else [ "http_proxy"; "HTTP_PROXY" ]
    in
    let value =
      match env_first_nonempty specific with
      | Some _ as v -> v
      | None -> env_first_nonempty [ "all_proxy"; "ALL_PROXY" ]
    in
    match value with
    | None -> None
    | Some value -> (
        let with_scheme =
          if String.contains value ':' then
            (* scheme present only if it is followed by ://;
               a bare host:port gets http:// like curl *)
            let rec has_scheme i =
              if i + 2 >= String.length value then false
              else if
                value.[i] = ':' && value.[i + 1] = '/'
                && value.[i + 2] = '/'
              then true
              else has_scheme (i + 1)
            in
            if has_scheme 0 then value else "http://" ^ value
          else "http://" ^ value
        in
        match parse_url with_scheme with
        | Ok proxy_url
          when proxy_url.scheme = "http"
               || proxy_url.scheme = "https" ->
            Some
              {
                proxy_url;
                proxy_auth =
                  basic_auth_of_userinfo proxy_url.userinfo;
              }
        | Ok _ ->
            (* another kind of proxy (socks5://...): Bun ignores
               the value and connects directly *)
            None
        | Error _ ->
            (* never echo the value: it may carry credentials *)
            failwith
              "sqrequest: invalid proxy URL in environment")

(* Channel that first drains [prefix] (bytes a buffered reader
   already pulled past a CONNECT response head), then the
   underlying channel. *)
let channel_with_prefix prefix ch =
  if prefix = "" then ch
  else begin
    let pos = ref 0 in
    {
      ch with
      read =
        (fun buf off len ->
          if !pos < String.length prefix then begin
            let take = min len (String.length prefix - !pos) in
            Bytes.blit_string prefix !pos buf off take;
            pos := !pos + take;
            take
          end
          else ch.read buf off len);
    }
  end

let authority_of url =
  if String.contains url.host ':' then
    Printf.sprintf "[%s]:%d" url.host url.port
  else Printf.sprintf "%s:%d" url.host url.port

(* Connect for one fetch hop, through the environment proxy
   when one applies. Returns the channel, the request target
   (origin-form direct / through CONNECT, absolute-form for a
   plain-http target via proxy), and extra headers for the
   proxy leg (Proxy-Authorization on the absolute-form leg;
   the CONNECT leg carries it in the CONNECT request itself). *)
let connect_target url =
  match proxy_for url with
  | None -> (
      match connect url with
      | Ok ch -> (ch, url.path, [])
      | Error e -> failwith e)
  | Some { proxy_url; proxy_auth } ->
      let proxy_ch =
        if proxy_url.scheme = "https" then
          match
            Tls.connect ~host:proxy_url.host ~port:proxy_url.port
          with
          | Ok c -> channel_of_tls c
          | Error e -> failwith e
        else connect_plain ~host:proxy_url.host ~port:proxy_url.port
      in
      let auth_headers =
        match proxy_auth with
        | Some auth -> [ ("Proxy-Authorization", auth) ]
        | None -> []
      in
      if url.scheme = "https" then begin
        let authority = authority_of url in
        let request =
          let buf = Buffer.create 256 in
          Buffer.add_string buf
            ("CONNECT " ^ authority ^ " HTTP/1.1\r\n");
          Buffer.add_string buf ("Host: " ^ authority ^ "\r\n");
          List.iter
            (fun (k, v) ->
              Buffer.add_string buf (k ^ ": " ^ v ^ "\r\n"))
            auth_headers;
          Buffer.add_string buf "Proxy-Connection: Keep-Alive\r\n";
          Buffer.add_string buf "\r\n";
          Buffer.contents buf
        in
        (try
           proxy_ch.write_all request;
           let r = make_reader proxy_ch in
           let rec read_connect_head () =
             let head = read_head r in
             if head = "" then
               failwith
                 "ERR_PROXY_TUNNEL: proxy closed the CONNECT \
                  tunnel";
             let status, text, _headers = parse_head head in
             if status >= 100 && status < 200 && status <> 101 then
               read_connect_head ()
             else (status, text, r)
           in
           let status, text, r = read_connect_head () in
           if status < 200 || status >= 300 then
             failwith
               (Printf.sprintf
                  "ERR_PROXY_TUNNEL: proxy CONNECT to %s failed \
                   with status %d %s"
                  authority status text);
           let prefix =
             Bytes.sub_string r.buf r.start r.len
           in
           let tunnel = channel_with_prefix prefix proxy_ch in
           match
             Tls.connect_over ~host:url.host ~port:url.port
               ~raw_read:tunnel.read
               ~raw_write_all:tunnel.write_all
               ~raw_close:tunnel.close
           with
           | Ok c ->
               ( {
                   (channel_of_tls c) with
                   set_read_timeout = proxy_ch.set_read_timeout;
                 },
                 url.path,
                 [] )
           | Error e -> failwith e
         with e ->
           (try proxy_ch.close () with _ -> ());
           raise e)
      end
      else
        ( proxy_ch,
          url.scheme ^ "://" ^ url.host_header ^ url.path,
          auth_headers )

(* ---------- pull source: framed response body ---------- *)

type source = { read : Bytes.t -> int -> int -> int }

let empty_source = { read = (fun _ _ _ -> 0) }

let body_source r ~meth ~status ~headers =
  let header name = List.assoc_opt name headers in
  if
    meth = "HEAD" || status = 204 || status = 304
    || (status >= 100 && status < 200)
  then empty_source
  else
    match header "transfer-encoding" with
    | Some te
      when String.lowercase_ascii (String.trim te) = "chunked" ->
        let remaining = ref 0 in
        let finished = ref false in
        let need_crlf = ref false in
        {
          read =
            (fun out off len ->
              if !finished || len = 0 then 0
              else begin
                if !need_crlf then begin
                  ignore (read_line r);
                  need_crlf := false
                end;
                if !remaining = 0 then begin
                  let line = read_line r in
                  if line = "" && r.eof && r.len = 0 then
                    failwith "sqrequest: truncated chunked response body";
                  let size_s =
                    match String.index_opt line ';' with
                    | Some i -> String.sub line 0 i
                    | None -> line
                  in
                  let size_s = String.trim size_s in
                  let valid_hex =
                    size_s <> ""
                    && String.for_all
                         (fun c ->
                           (c >= '0' && c <= '9')
                           || (c >= 'a' && c <= 'f')
                           || (c >= 'A' && c <= 'F'))
                         size_s
                  in
                  match
                    if valid_hex then int_of_string_opt ("0x" ^ size_s)
                    else None
                  with
                  | Some 0 ->
                      let rec trailers () =
                        if read_line r <> "" then trailers ()
                      in
                      trailers ();
                      finished := true
                  | Some size -> remaining := size
                  | None ->
                      failwith "sqrequest: bad chunk size"
                end;
                if !finished then 0
                else begin
                  let want = min len !remaining in
                  let n = reader_read r out off want in
                  if n = 0 then
                    failwith "sqrequest: truncated chunked response body"
                  else begin
                    remaining := !remaining - n;
                    if !remaining = 0 then need_crlf := true;
                    n
                  end
                end
              end);
        }
    | _ -> (
        match header "content-length" with
        | Some cl -> (
            let cl = String.trim cl in
            let valid =
              cl <> ""
              && String.for_all (fun c -> c >= '0' && c <= '9') cl
            in
            match if valid then int_of_string_opt cl else None with
            | Some total ->
                let remaining = ref total in
                {
                  read =
                    (fun out off len ->
                      if !remaining <= 0 || len = 0 then 0
                      else begin
                        let n =
                          reader_read r out off (min len !remaining)
                        in
                        if n = 0 then
                          failwith
                            (Printf.sprintf
                               "sqrequest: truncated response body \
                                (%d of %d bytes missing)"
                               !remaining total);
                        remaining := !remaining - n;
                        n
                      end);
                }
            | None ->
                failwith
                  ("sqrequest: invalid content-length: " ^ cl))
        | None -> { read = (fun out off len -> reader_read r out off len) })

(* ---------- pure-OCaml streaming inflate (gzip/deflate) ---------- *)

let crc_table =
  Array.init 256 (fun i ->
      let c = ref i in
      for _ = 1 to 8 do
        c :=
          if !c land 1 <> 0 then 0xEDB88320 lxor (!c lsr 1)
          else !c lsr 1
      done;
      !c)

type huff = { counts : int array; symbols : int array }

let build_huff lengths =
  let counts = Array.make 16 0 in
  Array.iter (fun l -> counts.(l) <- counts.(l) + 1) lengths;
  counts.(0) <- 0;
  let offsets = Array.make 16 0 in
  for len = 1 to 14 do
    offsets.(len + 1) <- offsets.(len) + counts.(len)
  done;
  let total = Array.fold_left ( + ) 0 counts in
  let symbols = Array.make total 0 in
  Array.iteri
    (fun sym l ->
      if l <> 0 then begin
        symbols.(offsets.(l)) <- sym;
        offsets.(l) <- offsets.(l) + 1
      end)
    lengths;
  { counts; symbols }

let fixed_lit =
  build_huff
    (Array.init 288 (fun i ->
         if i < 144 then 8 else if i < 256 then 9
         else if i < 280 then 7
         else 8))

let fixed_dist = build_huff (Array.make 30 5)

let length_bases =
  [| 3; 4; 5; 6; 7; 8; 9; 10; 11; 13; 15; 17; 19; 23; 27; 31; 35;
     43; 51; 59; 67; 83; 99; 115; 131; 163; 195; 227; 258 |]

let length_extra =
  [| 0; 0; 0; 0; 0; 0; 0; 0; 1; 1; 1; 1; 2; 2; 2; 2; 3; 3; 3; 3;
     4; 4; 4; 4; 5; 5; 5; 5; 0 |]

let dist_bases =
  [| 1; 2; 3; 4; 5; 7; 9; 13; 17; 25; 33; 49; 65; 97; 129; 193;
     257; 385; 513; 769; 1025; 1537; 2049; 3073; 4097; 6145; 8193;
     12289; 16385; 24577 |]

let dist_extra =
  [| 0; 0; 0; 0; 1; 1; 2; 2; 3; 3; 4; 4; 5; 5; 6; 6; 7; 7; 8; 8;
     9; 9; 10; 10; 11; 11; 12; 12; 13; 13 |]

type wrapper = Gzip | Zlib_or_raw

type inflate_stage =
  | Need_wrapper_header
  | Need_block_header
  | Stored of int ref
  | Compressed of huff * huff
  | Need_trailer
  | Done

let inflate_source wrapper src =
  let in_buf = Bytes.create 32768 in
  let in_pos = ref 0 in
  let in_len = ref 0 in
  let in_eof = ref false in
  let pushback = ref [] in
  let bitbuf = ref 0 in
  let bitcnt = ref 0 in
  let window = Bytes.create 32768 in
  let win_pos = ref 0 in
  let out_buf = Bytes.create 32768 in
  let out_pos = ref 0 in
  let out_len = ref 0 in
  let stage = ref Need_wrapper_header in
  let block_final = ref false in
  let pending_match = ref None in
  let crc = ref 0xFFFFFFFF in
  let member_total = ref 0 in
  let is_gzip = ref (wrapper = Gzip) in
  let is_zlib = ref false in
  let truncated () =
    failwith "sqrequest: truncated compressed stream"
  in
  let next_byte_opt () =
    match !pushback with
    | b :: rest ->
        pushback := rest;
        Some b
    | [] ->
        if !in_pos >= !in_len then begin
          if !in_eof then None
          else begin
            let n = src.read in_buf 0 (Bytes.length in_buf) in
            if n = 0 then begin
              in_eof := true;
              None
            end
            else begin
              in_pos := 0;
              in_len := n;
              let b = Char.code (Bytes.get in_buf 0) in
              in_pos := 1;
              Some b
            end
          end
        end
        else begin
          let b = Char.code (Bytes.get in_buf !in_pos) in
          incr in_pos;
          Some b
        end
  in
  let next_byte () =
    match next_byte_opt () with Some b -> b | None -> truncated ()
  in
  let bits n =
    while !bitcnt < n do
      let b = next_byte () in
      bitbuf := !bitbuf lor (b lsl !bitcnt);
      bitcnt := !bitcnt + 8
    done;
    let v = !bitbuf land ((1 lsl n) - 1) in
    bitbuf := !bitbuf lsr n;
    bitcnt := !bitcnt - n;
    v
  in
  let decode h =
    let code = ref 0 in
    let first = ref 0 in
    let index = ref 0 in
    let result = ref (-1) in
    let len = ref 1 in
    while !result < 0 && !len <= 15 do
      code := !code lor bits 1;
      let count = h.counts.(!len) in
      if !code - !first < count then
        result := h.symbols.(!index + !code - !first)
      else begin
        index := !index + count;
        first := (!first + count) lsl 1;
        code := !code lsl 1;
        incr len
      end
    done;
    if !result < 0 then
      failwith "sqrequest: invalid deflate Huffman code";
    !result
  in
  let emit b =
    Bytes.set out_buf !out_len (Char.chr b);
    incr out_len;
    Bytes.set window !win_pos (Char.chr b);
    win_pos := (!win_pos + 1) land 32767;
    crc :=
      crc_table.((!crc lxor b) land 0xFF) lxor (!crc lsr 8);
    incr member_total
  in
  let parse_gzip_header first =
    if first <> 0x1F || next_byte () <> 0x8B then
      failwith "sqrequest: bad gzip header";
    if next_byte () <> 8 then
      failwith "sqrequest: bad gzip method";
    let flags = next_byte () in
    for _ = 1 to 6 do
      ignore (next_byte ())
    done;
    if flags land 0x04 <> 0 then begin
      let xlen_lo = next_byte () in
      let xlen = xlen_lo lor (next_byte () lsl 8) in
      for _ = 1 to xlen do
        ignore (next_byte ())
      done
    end;
    if flags land 0x08 <> 0 then
      while next_byte () <> 0 do
        ()
      done;
    if flags land 0x10 <> 0 then
      while next_byte () <> 0 do
        ()
      done;
    if flags land 0x02 <> 0 then begin
      ignore (next_byte ());
      ignore (next_byte ())
    end;
    crc := 0xFFFFFFFF;
    member_total := 0;
    win_pos := 0;
    stage := Need_block_header
  in
  let parse_wrapper_header () =
    match wrapper with
    | Gzip -> parse_gzip_header (next_byte ())
    | Zlib_or_raw -> (
        match next_byte_opt () with
        | None -> stage := Done
        | Some b0 -> (
            match next_byte_opt () with
            | None -> truncated ()
            | Some b1 ->
                if
                  b0 land 0x0F = 8
                  && ((b0 lsl 8) lor b1) mod 31 = 0
                then begin
                  is_zlib := true;
                  stage := Need_block_header
                end
                else begin
                  pushback := [ b0; b1 ];
                  stage := Need_block_header
                end))
  in
  let parse_block_header () =
    block_final := bits 1 = 1;
    match bits 2 with
    | 0 ->
        bitbuf := 0;
        bitcnt := 0;
        (* sequential lets: OCaml argument evaluation order is
           unspecified, so multi-byte reads must not share an
           expression *)
        let len_lo = next_byte () in
        let len = len_lo lor (next_byte () lsl 8) in
        let nlen_lo = next_byte () in
        let nlen = nlen_lo lor (next_byte () lsl 8) in
        if len lxor nlen <> 0xFFFF then
          failwith "sqrequest: bad stored block length";
        stage := Stored (ref len)
    | 1 -> stage := Compressed (fixed_lit, fixed_dist)
    | 2 ->
        let hlit = bits 5 + 257 in
        let hdist = bits 5 + 1 in
        let hclen = bits 4 + 4 in
        let order =
          [| 16; 17; 18; 0; 8; 7; 9; 6; 10; 5; 11; 4; 12; 3; 13; 2;
             14; 1; 15 |]
        in
        let code_lengths = Array.make 19 0 in
        for i = 0 to hclen - 1 do
          code_lengths.(order.(i)) <- bits 3
        done;
        let code_huff = build_huff code_lengths in
        let lengths = Array.make (hlit + hdist) 0 in
        let i = ref 0 in
        while !i < hlit + hdist do
          let sym = decode code_huff in
          if sym < 16 then begin
            lengths.(!i) <- sym;
            incr i
          end
          else if sym = 16 then begin
            if !i = 0 then
              failwith "sqrequest: bad dynamic Huffman repeat";
            let prev = lengths.(!i - 1) in
            let repeat = 3 + bits 2 in
            for _ = 1 to repeat do
              if !i < Array.length lengths then
                lengths.(!i) <- prev;
              incr i
            done
          end
          else if sym = 17 then i := !i + 3 + bits 3
          else i := !i + 11 + bits 7
        done;
        let lit =
          build_huff (Array.sub lengths 0 hlit)
        in
        let dist =
          build_huff (Array.sub lengths hlit hdist)
        in
        stage := Compressed (lit, dist)
    | _ -> failwith "sqrequest: invalid deflate block type"
  in
  let parse_trailer () =
    bitbuf := 0;
    bitcnt := 0;
    if !is_gzip then begin
      let read_u32 () =
        let b0 = next_byte () in
        let b1 = next_byte () in
        let b2 = next_byte () in
        let b3 = next_byte () in
        b0 lor (b1 lsl 8) lor (b2 lsl 16) lor (b3 lsl 24)
      in
      let expected_crc = read_u32 () in
      let isize = read_u32 () in
      if expected_crc <> (!crc lxor 0xFFFFFFFF) land 0xFFFFFFFF
         || isize <> !member_total land 0xFFFFFFFF
      then failwith "sqrequest: gzip CRC/size mismatch";
      (* concatenated members: another header may follow *)
      match next_byte_opt () with
      | None -> stage := Done
      | Some first -> parse_gzip_header first
    end
    else if !is_zlib then begin
      for _ = 1 to 4 do
        ignore (next_byte ())
      done;
      stage := Done
    end
    else stage := Done
  in
  let step () =
    match !stage with
    | Done -> ()
    | Need_wrapper_header -> parse_wrapper_header ()
    | Need_block_header -> parse_block_header ()
    | Need_trailer -> parse_trailer ()
    | Stored remaining ->
        if !remaining = 0 then
          stage :=
            (if !block_final then Need_trailer
             else Need_block_header)
        else begin
          let space = Bytes.length out_buf - !out_len in
          let want = min space !remaining in
          let copied = ref 0 in
          while !copied < want do
            emit (next_byte ());
            incr copied
          done;
          remaining := !remaining - !copied
        end
    | Compressed (lit, dist) -> (
        match !pending_match with
        | Some (len, distance) ->
            let space = Bytes.length out_buf - !out_len in
            let n = min space len in
            for _ = 1 to n do
              let b =
                Char.code
                  (Bytes.get window
                     ((!win_pos - distance) land 32767))
              in
              emit b
            done;
            pending_match :=
              (if len - n = 0 then None else Some (len - n, distance))
        | None ->
            let sym = decode lit in
            if sym < 256 then emit sym
            else if sym = 256 then
              stage :=
                (if !block_final then Need_trailer
                 else Need_block_header)
            else begin
              let idx = sym - 257 in
              if idx >= Array.length length_bases then
                failwith "sqrequest: bad deflate length symbol";
              let len =
                length_bases.(idx) + bits length_extra.(idx)
              in
              let dsym = decode dist in
              if dsym >= Array.length dist_bases then
                failwith "sqrequest: bad deflate distance symbol";
              let distance =
                dist_bases.(dsym) + bits dist_extra.(dsym)
              in
              if distance > !member_total then
                failwith "sqrequest: deflate distance too far back";
              pending_match := Some (len, distance)
            end)
  in
  let fill_out () =
    out_pos := 0;
    out_len := 0;
    while
      !out_len < Bytes.length out_buf && !stage <> Done
    do
      step ()
    done
  in
  {
    read =
      (fun out off len ->
        if len = 0 then 0
        else begin
          if !out_pos >= !out_len then fill_out ();
          let take = min len (!out_len - !out_pos) in
          Bytes.blit out_buf !out_pos out off take;
          out_pos := !out_pos + take;
          take
        end);
  }

(* br/zstd through dlopen (sq_stubs.c), bridged to a pull source
   with a pipe + thread so it composes with the inflate source
   and streams with bounded memory (pipe buffer backpressure). *)
let dl_decoder_source kind src =
  let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
  let error = ref None in
  let worker =
    Thread.create
      (fun () ->
        (try
           decode_dl kind
             (fun buf -> src.read buf 0 (Bytes.length buf))
             (fun chunk ->
               let b = Bytes.unsafe_of_string chunk in
               let rec go off =
                 if off < Bytes.length b then
                   go
                     (off
                      + Unix.write pipe_w b off
                          (Bytes.length b - off))
               in
               go 0)
         with e -> error := Some e);
        (try Unix.close pipe_w with _ -> ()))
      ()
  in
  let joined = ref false in
  {
    read =
      (fun out off len ->
        let n = Unix.read pipe_r out off len in
        if n = 0 && not !joined then begin
          joined := true;
          Thread.join worker;
          (try Unix.close pipe_r with _ -> ());
          match !error with
          | Some e -> raise e
          | None -> ()
        end;
        n);
  }

let decoder_source encoding src =
  match String.lowercase_ascii (String.trim encoding) with
  | "" | "identity" -> src
  | "gzip" | "x-gzip" -> inflate_source Gzip src
  | "deflate" -> inflate_source Zlib_or_raw src
  | "br" -> dl_decoder_source "br" src
  | "zstd" -> dl_decoder_source "zstd" src
  | other ->
      failwith ("sqrequest: unsupported content-encoding " ^ other)

(* fetch decompresses transparently; encodings list in the order
   they were applied, so decode in reverse. *)
let decoded_source headers src =
  match List.assoc_opt "content-encoding" headers with
  | None -> src
  | Some value ->
      let encodings = String.split_on_char ',' value in
      List.fold_left
        (fun s enc -> decoder_source enc s)
        src (List.rev encodings)

(* ---------- perform one request, streaming ---------- *)

type callbacks = {
  on_head : int -> string -> (string * string) list -> unit;
  on_chunk : string -> unit;
  is_cancelled : unit -> bool;
  register_close : (unit -> unit) -> unit;
}

let check_cancelled cb = if cb.is_cancelled () then raise Cancelled

let drain_source cb src =
  let buf = Bytes.create 65536 in
  let rec go () =
    check_cancelled cb;
    if src.read buf 0 (Bytes.length buf) > 0 then go ()
  in
  go ()

let stream_source cb src =
  let buf = Bytes.create 65536 in
  let rec go () =
    check_cancelled cb;
    let n = src.read buf 0 (Bytes.length buf) in
    if n > 0 then begin
      cb.on_chunk (Bytes.sub_string buf 0 n);
      go ()
    end
  in
  go ()

(* Fetch normalizes the standard methods to uppercase; custom
   methods keep their case. *)
let normalize_method meth =
  let upper = String.uppercase_ascii meth in
  if
    List.mem upper
      [ "DELETE"; "GET"; "HEAD"; "OPTIONS"; "POST"; "PUT" ]
  then upper
  else meth

let remove_dot_segments path =
  let query, path =
    match String.index_opt path '?' with
    | Some i ->
        ( String.sub path i (String.length path - i),
          String.sub path 0 i )
    | None -> ("", path)
  in
  let trailing_slash =
    String.length path > 0 && path.[String.length path - 1] = '/'
  in
  let segments =
    List.fold_left
      (fun acc seg ->
        match seg with
        | "" | "." -> acc
        | ".." -> (match acc with [] -> [] | _ :: rest -> rest)
        | seg -> seg :: acc)
      [] (String.split_on_char '/' path)
    |> List.rev
  in
  let joined = "/" ^ String.concat "/" segments in
  let joined =
    if trailing_slash && joined <> "/" then joined ^ "/" else joined
  in
  joined ^ query

(* Resolve a redirect Location against the current URL
   (RFC 3986 5.3, the shapes servers actually send). *)
let resolve_location url loc =
  let loc = String.trim loc in
  let loc =
    match String.index_opt loc '#' with
    | Some i -> String.sub loc 0 i
    | None -> loc
  in
  let origin_prefix = url.scheme ^ "://" ^ url.host_header in
  if loc = "" then origin_prefix ^ url.path
  else if
    String.length loc >= 2 && String.sub loc 0 2 = "//"
  then url.scheme ^ ":" ^ loc
  else if loc.[0] = '/' then
    origin_prefix ^ remove_dot_segments loc
  else if loc.[0] = '?' then begin
    let base_path =
      match String.index_opt url.path '?' with
      | Some i -> String.sub url.path 0 i
      | None -> url.path
    in
    origin_prefix ^ base_path ^ loc
  end
  else begin
    (* absolute URI with a scheme, or a relative path *)
    let scheme_end =
      let rec go i =
        if i >= String.length loc then None
        else
          match loc.[i] with
          | ':' -> Some i
          | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '+' | '-'
          | '.' ->
              go (i + 1)
          | _ -> None
      in
      if
        (loc.[0] >= 'a' && loc.[0] <= 'z')
        || (loc.[0] >= 'A' && loc.[0] <= 'Z')
      then go 1
      else None
    in
    match scheme_end with
    | Some _ -> loc
    | None ->
        let base_path =
          match String.index_opt url.path '?' with
          | Some i -> String.sub url.path 0 i
          | None -> url.path
        in
        let dir =
          match String.rindex_opt base_path '/' with
          | Some i -> String.sub base_path 0 (i + 1)
          | None -> "/"
        in
        origin_prefix ^ remove_dot_segments (dir ^ loc)
  end

let same_origin a b =
  a.scheme = b.scheme
  && String.lowercase_ascii a.host
     = String.lowercase_ascii b.host
  && a.port = b.port

let drop_headers names headers =
  List.filter
    (fun (k, _) ->
      not (List.mem (String.lowercase_ascii k) names))
    headers

(* Credential-bearing header names, stripped when a redirect
   crosses origin. The fetch standard only mandates deleting
   Authorization, but sqrequest is the provider transport:
   providers authenticate with api-key style headers (Anthropic
   x-api-key, Azure api-key, Google x-goog-api-key, ElevenLabs
   xi-api-key, Portkey x-portkey-api-key, Cloudflare
   cf-aig-authorization, Bifrost x-bf-vk, OpenRouter
   X-Provider-API-Keys, ...) and forwarding any of them to a
   redirect target on another origin leaks the key. Matching is
   by exact name plus narrow suffix/pattern rules below, so
   ordinary headers (content-type, x-request-id, accept, ...)
   are never dropped. A user-configured custom header with an
   unrecognised name cannot be classified here and still
   follows plain fetch semantics. *)
let header_name_is_credential name =
  let n = String.lowercase_ascii name in
  let len = String.length n in
  let ends_with suffix =
    let ls = String.length suffix in
    len >= ls && String.sub n (len - ls) ls = suffix
  in
  let starts_with prefix =
    let lp = String.length prefix in
    len >= lp && String.sub n 0 lp = prefix
  in
  let contains sub =
    let ls = String.length sub in
    let rec go i =
      i + ls <= len && (String.sub n i ls = sub || go (i + 1))
    in
    ls = 0 || go 0
  in
  List.mem n
    [ "authorization"; "proxy-authorization"; "cookie";
      "cookie2"; "api-key"; "apikey"; "api_key"; "x-api-key";
      "x-goog-api-key"; "ocp-apim-subscription-key";
      "x-amz-security-token"; "auth-token"; "x-bf-vk" ]
  (* *-api-key / *-api-keys / *-apikey: x-api-key,
     x-goog-api-key, xi-api-key, x-portkey-api-key,
     X-Provider-API-Keys, any x-<provider>-api-key *)
  || ends_with "-api-key" || ends_with "-api-keys"
  || ends_with "-apikey"
  (* cf-aig-authorization and friends *)
  || ends_with "authorization"
  (* token headers: x-auth-token, x-api-token,
     x-access-token, x-amz-security-token, x-session-token *)
  || ends_with "-auth-token" || ends_with "-api-token"
  || ends_with "-access-token" || ends_with "-security-token"
  || ends_with "-session-token"
  (* Azure APIM subscription keys *)
  || contains "subscription-key"
  (* x-azure-*key spellings *)
  || (starts_with "x-azure-" && ends_with "key")

let drop_credential_headers headers =
  List.filter
    (fun (k, _) -> not (header_name_is_credential k))
    headers

let rec perform ~meth ~url_s ~headers ~body ~redirects cb =
  check_cancelled cb;
  let meth = normalize_method meth in
  (* fetch rejects a body on GET/HEAD outright (TypeError in
     Bun); silently dropping it would send a different request
     than the caller asked for. An empty body is the protocol's
     spelling of no body and stays allowed. *)
  if (meth = "GET" || meth = "HEAD") && body <> "" then
    failwith "Request with GET/HEAD method cannot have body";
  let url =
    match parse_url url_s with
    | Ok u -> u
    | Error e -> failwith e
  in
  (* URL credentials become Basic Authorization unless the
     caller set the header (Bun fetch). *)
  let headers =
    match basic_auth_of_userinfo url.userinfo with
    | Some auth
      when not
             (List.exists
                (fun (k, _) ->
                  String.lowercase_ascii k = "authorization")
                headers) ->
        headers @ [ ("Authorization", auth) ]
    | _ -> headers
  in
  let ch, target, proxy_headers = connect_target url in
  let headers =
    (* a caller Proxy-Authorization wins over the proxy URL's *)
    if
      List.exists
        (fun (k, _) ->
          String.lowercase_ascii k = "proxy-authorization")
        headers
    then headers
    else headers @ proxy_headers
  in
  cb.register_close (fun () ->
      ch.shutdown ();
      ch.close ());
  let close () = ch.close () in
  try
    ch.write_all (build_request ~meth ~url ~target ~headers ~body);
    let r = make_reader ch in
    let rec read_final_head () =
      let head = read_head r in
      if head = "" then
        failwith "sqrequest: empty response from server";
      let status, text, resp_headers = parse_head head in
      if status >= 100 && status < 200 && status <> 101 then
        read_final_head ()
      else (status, text, resp_headers)
    in
    let status, text, resp_headers = read_final_head () in
    (* Head is in: body streaming gets the original 900s chunk
       budget instead of the 60s connect/head phase timeout. *)
    ch.set_read_timeout 900.;
    let src = body_source r ~meth ~status ~headers:resp_headers in
    if
      List.mem status [ 301; 302; 303; 307; 308 ]
      && redirects > 0
      && List.mem_assoc "location" resp_headers
    then begin
      let loc = List.assoc "location" resp_headers in
      drain_source cb src;
      close ();
      let next_url_s = resolve_location url loc in
      let meth', body' =
        if List.mem status [ 307; 308 ] || meth = "HEAD" then
          (meth, body)
        else ("GET", "")
      in
      (* Fetch redirect rules: Authorization is deleted when
         the hop crosses origin (scheme/host/port), so a token
         never leaks to the redirect target; sqrequest extends
         that to every credential header providers use
         (header_name_is_credential: Cookie, x-api-key,
         api-key, x-goog-api-key, ...). Same-origin hops keep
         all headers, and 307/308 keep method and body even
         cross-origin, per fetch semantics. When the body is
         dropped for GET the content headers go with it.
         Proxy-Authorization belongs to the proxy leg only and
         is re-derived per hop, never forwarded. An
         unparseable target fails closed (credentials dropped;
         the hop then errors in perform before connecting). *)
      let headers =
        drop_headers [ "proxy-authorization" ] headers
      in
      let headers =
        match parse_url next_url_s with
        | Ok next when same_origin url next -> headers
        | _ -> drop_credential_headers headers
      in
      let headers =
        if meth' = "GET" && meth <> "GET" then
          drop_headers
            [ "content-encoding"; "content-language";
              "content-location"; "content-type" ]
            headers
        else headers
      in
      perform ~meth:meth' ~url_s:next_url_s ~headers ~body:body'
        ~redirects:(redirects - 1) cb
    end
    else begin
      check_cancelled cb;
      cb.on_head status text resp_headers;
      stream_source cb (decoded_source resp_headers src);
      close ()
    end
  with e ->
    close ();
    raise e

(* ---------- stdout ---------- *)

let write_fd_all fd s =
  let b = Bytes.unsafe_of_string s in
  let rec go off =
    if off < Bytes.length b then
      go (off + Unix.write fd b off (Bytes.length b - off))
  in
  go 0

let write_stdout s = write_fd_all Unix.stdout s

(* ---------- one-shot (--curl-compat) ---------- *)

let read_all_stdin () =
  let buf = Buffer.create 65536 in
  let chunk = Bytes.create 65536 in
  let rec go () =
    let n = Unix.read Unix.stdin chunk 0 (Bytes.length chunk) in
    if n > 0 then begin
      Buffer.add_subbytes buf chunk 0 n;
      go ()
    end
  in
  go ();
  Buffer.contents buf

let error_message_of = function
  | Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) ->
      "ETIMEDOUT: sqrequest: timed out waiting for peer"
  | Unix.Unix_error (Unix.ETIMEDOUT, _, _) ->
      "ETIMEDOUT: sqrequest: connection timed out"
  | Unix.Unix_error (err, _, _) -> Unix.error_message err
  | Failure msg -> msg
  | e -> Printexc.to_string e

let error_code_of = function
  | Failure msg
    when String.length msg >= 16
         && String.sub msg 0 16 = "ERR_PROXY_TUNNEL" ->
      Some "ERR_PROXY_TUNNEL"
  | Unix.Unix_error (err, _, _) -> (
      match err with
      | Unix.ECONNREFUSED -> Some "ECONNREFUSED"
      | Unix.ECONNRESET -> Some "ECONNRESET"
      | Unix.ETIMEDOUT -> Some "ETIMEDOUT"
      | Unix.EHOSTUNREACH -> Some "EHOSTUNREACH"
      | Unix.ENETUNREACH -> Some "ENETUNREACH"
      | Unix.ENETDOWN -> Some "ENETDOWN"
      | Unix.EPIPE -> Some "EPIPE"
      | _ -> None)
  | Failure msg ->
      let codes =
        [
          "ENOTFOUND"; "EAI_AGAIN"; "ECONNREFUSED"; "ECONNRESET";
          "ETIMEDOUT"; "EHOSTUNREACH"; "ENETUNREACH"; "ENETDOWN";
          "ERR_TLS_CERT_VERIFICATION_FAILED"; "HOSTNAME_MISMATCH";
        ]
      in
      List.find_opt
        (fun code ->
          String.length msg >= String.length code
          && String.sub msg 0 (String.length code) = code)
        codes
  | _ -> None

let run_one_shot () =
  let input = read_all_stdin () in
  let meta, body =
    match String.index_opt input '\n' with
    | Some i ->
        ( String.sub input 0 i,
          String.sub input (i + 1) (String.length input - i - 1) )
    | None -> failwith "sqrequest: missing meta line"
  in
  let meta = parse_json meta in
  let url_s =
    match json_string_field meta "url" with
    | Some u -> u
    | None -> failwith "sqrequest: meta missing url"
  in
  let meth =
    json_string_field meta "method" |> Option.value ~default:"GET"
  in
  let headers = json_headers meta in
  let redirects =
    json_int_field meta "redirects" |> Option.value ~default:20
  in
  let cb =
    {
      on_head =
        (fun status text resp_headers ->
          let head = Buffer.create 1024 in
          Buffer.add_string head
            (Printf.sprintf "HTTP/1.1 %d %s\r\n" status text);
          List.iter
            (fun (k, v) ->
              Buffer.add_string head k;
              Buffer.add_string head ": ";
              Buffer.add_string head v;
              Buffer.add_string head "\r\n")
            resp_headers;
          Buffer.add_string head "\r\n";
          write_stdout (Buffer.contents head));
      on_chunk = write_stdout;
      is_cancelled = (fun () -> false);
      register_close = (fun _ -> ());
    }
  in
  perform ~meth ~url_s ~headers ~body ~redirects cb

(* ---------- resident host mode ---------- *)

type host_entry = {
  cancelled : bool ref;
  close_fn : (unit -> unit) option ref;
}

external sq_malloc_tune : unit -> unit = "sq_malloc_tune"
external sq_malloc_trim : unit -> unit = "sq_malloc_trim"
external sq_trim_file_text : unit -> int = "sq_trim_file_text"

let tight_mem = ref false

(* --mem tier (OPENCODE_MEM, inherited from occ): smaller minor heap
   and a tighter major GC under a small session budget *)
let tune_gc () =
  let mb =
    match Sys.getenv_opt "OPENCODE_MEM" with
    | Some s -> (try int_of_string (String.trim s) with _ -> 0)
    | None -> (
        match Sys.getenv_opt "OPENCODE_LOW_MEM" with
        | Some ("1" | "true" | "yes" | "on") -> 128
        | Some "2" -> 64
        | _ -> 0)
  in
  if mb > 0 && mb < 1024 then begin
    tight_mem := true;
    sq_malloc_tune ();
    Gc.set
      {
        (Gc.get ()) with
        Gc.space_overhead = 40;
        minor_heap_size = (if mb < 96 then 32 * 1024 else 64 * 1024);
      }
  end

let run_host () =
  tune_gc ();
  let stdout_mutex = Mutex.create () in
  let registry : (int, host_entry) Hashtbl.t = Hashtbl.create 16 in
  let registry_mutex = Mutex.create () in
  let send_frame line payload =
    Mutex.lock stdout_mutex;
    (try
       write_stdout line;
       (match payload with
        | Some p -> write_stdout p
        | None -> ())
     with e ->
       Mutex.unlock stdout_mutex;
       raise e);
    Mutex.unlock stdout_mutex
  in
  let stdin_channel =
    {
      read = (fun buf off len -> Unix.read Unix.stdin buf off len);
      write_all = (fun _ -> ());
      close = (fun () -> ());
      shutdown = (fun () -> ());
      set_read_timeout = (fun _ -> ());
    }
  in
  let stdin_reader = make_reader stdin_channel in
  let read_exact_string n =
    let buf = Buffer.create n in
    let chunk = Bytes.create (min 65536 (max 1 n)) in
    let remaining = ref n in
    while !remaining > 0 do
      let got =
        reader_read stdin_reader chunk 0
          (min !remaining (Bytes.length chunk))
      in
      if got = 0 then failwith "sqrequest: truncated request frame";
      Buffer.add_subbytes buf chunk 0 got;
      remaining := !remaining - got
    done;
    Buffer.contents buf
  in
  let worker id entry meta body =
    let finish () =
      Mutex.lock registry_mutex;
      (match Hashtbl.find_opt registry id with
       | Some e when e == entry -> Hashtbl.remove registry id
       | _ -> ());
      let idle = Hashtbl.length registry = 0 in
      Mutex.unlock registry_mutex;
      (* resident host: a request body (the whole conversation,
         MBs on a long session) and its copies would otherwise
         keep the heap at its high-water mark for the life of the
         process; with nothing in flight, give it back (a few ms,
         off the TUI's process) *)
      if idle && (Gc.quick_stat ()).Gc.heap_words > 512 * 1024 then
        Gc.compact ();
      if idle && !tight_mem then begin
        sq_malloc_trim ();
        ignore (sq_trim_file_text ())
      end
    in
    (try
       let url_s =
         match json_string_field meta "url" with
         | Some u -> u
         | None -> failwith "sqrequest: meta missing url"
       in
       let meth =
         json_string_field meta "method"
         |> Option.value ~default:"GET"
       in
       let headers = json_headers meta in
       let redirects =
         json_int_field meta "redirects" |> Option.value ~default:20
       in
       let cb =
         {
           on_head =
             (fun status text resp_headers ->
               let headers_json =
                 resp_headers
                 |> List.map (fun (k, v) ->
                        Printf.sprintf "[\"%s\",\"%s\"]"
                          (json_escape k) (json_escape v))
                 |> String.concat ","
               in
               send_frame
                 (Printf.sprintf
                    "{\"id\":%d,\"type\":\"head\",\"status\":%d,\
                     \"statusText\":\"%s\",\"headers\":[%s]}\n"
                    id status (json_escape text) headers_json)
                 None);
           on_chunk =
             (fun chunk ->
               send_frame
                 (Printf.sprintf
                    "{\"id\":%d,\"type\":\"chunk\",\"len\":%d}\n" id
                    (String.length chunk))
                 (Some chunk));
           is_cancelled = (fun () -> !(entry.cancelled));
           register_close =
             (fun close ->
               entry.close_fn := Some close;
               if !(entry.cancelled) then close ());
         }
       in
       perform ~meth ~url_s ~headers ~body ~redirects cb;
       if not !(entry.cancelled) then
         send_frame
           (Printf.sprintf "{\"id\":%d,\"type\":\"end\"}\n" id)
           None
     with
     | Cancelled -> ()
     | e ->
         if not !(entry.cancelled) then begin
           let code =
             match error_code_of e with
             | Some c ->
                 Printf.sprintf ",\"code\":\"%s\"" (json_escape c)
             | None -> ""
           in
           try
             send_frame
               (Printf.sprintf
                  "{\"id\":%d,\"type\":\"error\",\"message\":\"%s\"%s}\n"
                  id
                  (json_escape (error_message_of e))
                  code)
               None
           with _ -> ()
         end);
    finish ()
  in
  let rec loop () =
    let line = read_line stdin_reader in
    if line = "" && stdin_reader.eof && stdin_reader.len = 0 then ()
    else begin
      let meta = parse_json line in
      let id = json_int_field meta "id" |> Option.value ~default:0 in
      if json_bool_field meta "cancel" then begin
        Mutex.lock registry_mutex;
        let entry = Hashtbl.find_opt registry id in
        Mutex.unlock registry_mutex;
        (match entry with
         | Some entry ->
             entry.cancelled := true;
             (match !(entry.close_fn) with
              | Some close -> (try close () with _ -> ())
              | None -> ())
         | None -> ());
        loop ()
      end
      else begin
        let body_len =
          json_int_field meta "body_len" |> Option.value ~default:0
        in
        let body = read_exact_string body_len in
        let entry =
          { cancelled = ref false; close_fn = ref None }
        in
        Mutex.lock registry_mutex;
        Hashtbl.replace registry id entry;
        Mutex.unlock registry_mutex;
        ignore (Thread.create (fun () -> worker id entry meta body) ());
        loop ()
      end
    end
  in
  loop ()

(* ---------- WebSocket client mode (--ws) ---------- *)

(* NDJSON contract identical to the legacy Bun WS host in
   responses_ws.ml, so the pool/continuation logic is unchanged:
     stdin:  {"init":true,"url":"wss://..","headers":{..}}
             {"message":"<frame text>"} | {"close":true}
     stdout: {"ready":true} | {"frame":".."} | {"error":".."}
             | {"closed":<code>}
   RFC 6455 client: masked frames, fragmentation reassembly,
   ping->pong, close handshake. wss goes through Sq_tls (Bun
   ClientHello shape), ws is plain. *)

let ws_base64 s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < String.length s then
           alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < String.length s then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let ws_random_bytes n =
  let fd = Unix.openfile "/dev/urandom" [ Unix.O_RDONLY ] 0 in
  let buf = Bytes.create n in
  let rec go off =
    if off < n then go (off + Unix.read fd buf off (n - off))
  in
  go 0;
  Unix.close fd;
  Bytes.to_string buf

let ws_send_frame ch opcode payload =
  let mask = ws_random_bytes 4 in
  let len = String.length payload in
  let buf = Buffer.create (len + 14) in
  Buffer.add_char buf (Char.chr (0x80 lor opcode));
  if len < 126 then Buffer.add_char buf (Char.chr (0x80 lor len))
  else if len <= 0xffff then begin
    Buffer.add_char buf (Char.chr (0x80 lor 126));
    Buffer.add_char buf (Char.chr (len lsr 8));
    Buffer.add_char buf (Char.chr (len land 0xff))
  end
  else begin
    Buffer.add_char buf (Char.chr (0x80 lor 127));
    for i = 7 downto 0 do
      Buffer.add_char buf (Char.chr ((len lsr (8 * i)) land 0xff))
    done
  end;
  Buffer.add_string buf mask;
  Buffer.add_string buf
    (String.init len (fun i ->
         Char.chr (Char.code payload.[i] lxor Char.code mask.[i mod 4])));
  ch.write_all (Buffer.contents buf)

let ws_read_exact reader n =
  let buf = Bytes.create n in
  let rec go off =
    if off < n then begin
      let got = reader_read reader buf off (n - off) in
      if got = 0 then failwith "sqrequest ws: connection closed";
      go (off + got)
    end
  in
  go 0;
  Bytes.to_string buf

let run_ws () =
  let stdout_mutex = Mutex.create () in
  let emit line =
    Mutex.lock stdout_mutex;
    (try write_stdout (line ^ "\n") with _ -> ());
    Mutex.unlock stdout_mutex
  in
  let stdin_channel =
    {
      read = (fun buf off len -> Unix.read Unix.stdin buf off len);
      write_all = (fun _ -> ());
      close = (fun () -> ());
      shutdown = (fun () -> ());
      set_read_timeout = (fun _ -> ());
    }
  in
  let stdin_reader = make_reader stdin_channel in
  let init_line = read_line stdin_reader in
  let init = parse_json init_line in
  let url_s =
    match json_string_field init "url" with
    | Some u -> u
    | None -> failwith "sqrequest ws: init missing url"
  in
  let headers = json_headers init in
  let url =
    match parse_url url_s with
    | Ok url -> url
    | Error e -> failwith e
  in
  let ch =
    match connect url with Ok ch -> ch | Error e -> failwith e
  in
  let key = ws_base64 (ws_random_bytes 16) in
  let request =
    let buf = Buffer.create 1024 in
    Buffer.add_string buf ("GET " ^ url.path ^ " HTTP/1.1\r\n");
    Buffer.add_string buf ("Host: " ^ url.host_header ^ "\r\n");
    Buffer.add_string buf
      "Upgrade: websocket\r\nConnection: Upgrade\r\n";
    Buffer.add_string buf ("Sec-WebSocket-Key: " ^ key ^ "\r\n");
    Buffer.add_string buf "Sec-WebSocket-Version: 13\r\n";
    List.iter
      (fun (k, v) ->
        let lower = String.lowercase_ascii k in
        if
          not
            (List.mem lower
               [ "host"; "upgrade"; "connection"; "sec-websocket-key";
                 "sec-websocket-version"; "content-length" ])
        then Buffer.add_string buf (k ^ ": " ^ v ^ "\r\n"))
      headers;
    Buffer.add_string buf "\r\n";
    Buffer.contents buf
  in
  ch.write_all request;
  let reader = make_reader ch in
  let head = read_head reader in
  let status, _text, _resp_headers = parse_head head in
  if status <> 101 then
    failwith
      (Printf.sprintf "sqrequest ws: handshake status %d" status);
  ch.set_read_timeout 900.;
  emit "{\"ready\":true}";
  let send_mutex = Mutex.create () in
  let send_frame opcode payload =
    Mutex.lock send_mutex;
    (try ws_send_frame ch opcode payload with _ -> ());
    Mutex.unlock send_mutex
  in
  (* stdin -> socket *)
  let _stdin_thread =
    Thread.create
      (fun () ->
        let rec loop () =
          let line = read_line stdin_reader in
          if line = "" && stdin_reader.eof && stdin_reader.len = 0 then begin
            send_frame 8 "\x03\xe8";
            ch.close ()
          end
          else begin
            let msg = parse_json line in
            if json_bool_field msg "close" then begin
              send_frame 8 "\x03\xe8";
              ch.close ();
              exit 0
            end;
            (match json_string_field msg "message" with
             | Some text -> send_frame 1 text
             | None -> ());
            loop ()
          end
        in
        try loop () with _ -> ())
      ()
  in
  (* socket -> stdout, reassembling fragmented messages *)
  let fragment = Buffer.create 4096 in
  let rec loop () =
    let header = ws_read_exact reader 2 in
    let b0 = Char.code header.[0] and b1 = Char.code header.[1] in
    let fin = b0 land 0x80 <> 0 in
    let opcode = b0 land 0x0f in
    let masked = b1 land 0x80 <> 0 in
    let short_len = b1 land 0x7f in
    let payload_len =
      if short_len < 126 then short_len
      else if short_len = 126 then begin
        let ext = ws_read_exact reader 2 in
        (Char.code ext.[0] lsl 8) lor Char.code ext.[1]
      end
      else begin
        let ext = ws_read_exact reader 8 in
        let value = ref 0 in
        String.iter
          (fun c -> value := (!value lsl 8) lor Char.code c)
          ext;
        !value
      end
    in
    if payload_len < 0 || payload_len > 64 * 1024 * 1024 then
      failwith "sqrequest ws: frame too large";
    let mask = if masked then ws_read_exact reader 4 else "" in
    let payload = ws_read_exact reader payload_len in
    let payload =
      if masked then
        String.init payload_len (fun i ->
            Char.chr
              (Char.code payload.[i] lxor Char.code mask.[i mod 4]))
      else payload
    in
    (match opcode with
     | 8 ->
         let code =
           if payload_len >= 2 then
             (Char.code payload.[0] lsl 8) lor Char.code payload.[1]
           else 1006
         in
         emit (Printf.sprintf "{\"closed\":%d}" code);
         ch.close ();
         exit 0
     | 9 -> send_frame 10 payload
     | 10 -> ()
     | 0 | 1 | 2 ->
         Buffer.add_string fragment payload;
         if fin then begin
           let text = Buffer.contents fragment in
           Buffer.clear fragment;
           emit
             (Printf.sprintf "{\"frame\":\"%s\"}" (json_escape text))
         end
     | _ -> ());
    loop ()
  in
  (try loop ()
   with e ->
     emit
       (Printf.sprintf "{\"error\":\"%s\"}"
          (json_escape (error_message_of e)));
     emit "{\"closed\":1006}")

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  try
    match Array.to_list Sys.argv with
    | [ _ ] -> run_host ()
    | [ _; "--curl-compat" ] -> run_one_shot ()
    | [ _; "--ws" ] -> run_ws ()
    | [ _; ("--help" | "-h") ] ->
        print_string
          "sqrequest — standalone Bun-fetch replacement\n\
           usage: sqrequest             resident host mode (frames \
           on stdin/stdout)\n\
           \       sqrequest --curl-compat  one-shot meta+body on \
           stdin, curl -i shape on stdout\n"
    | _ ->
        prerr_string "sqrequest: unknown arguments\n";
        exit 2
  with e ->
    prerr_string (error_message_of e);
    prerr_newline ();
    exit 1
