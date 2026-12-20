(* Verbatim extract of lib/provider_bedrock.ml: sha256/hmac (47-188), credentials (190-195), split_url/uri_encode/canonical_query/sign_request (253-376). *)
let sha256_raw text =
  let k =
    [|
      0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl;
      0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l; 0xd807aa98l; 0x12835b01l;
      0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l;
      0xc19bf174l; 0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
      0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal; 0x983e5152l;
      0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l;
      0x06ca6351l; 0x14292967l; 0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl;
      0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
      0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l;
      0xd6990624l; 0xf40e3585l; 0x106aa070l; 0x19a4c116l; 0x1e376c08l;
      0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl;
      0x682e6ff3l; 0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
      0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
    |]
  in
  let h =
    [|
      0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl;
      0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
    |]
  in
  let rotr x n =
    Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))
  in
  let length = String.length text in
  let padded_length = ((length + 9 + 63) / 64) * 64 in
  let padded = Bytes.make padded_length '\000' in
  Bytes.blit_string text 0 padded 0 length;
  Bytes.set padded length '\128';
  let bit_length = Int64.mul (Int64.of_int length) 8L in
  for i = 0 to 7 do
    Bytes.set padded
      (padded_length - 1 - i)
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical bit_length (i * 8)) 0xffL)))
  done;
  let w = Array.make 64 0l in
  for block = 0 to padded_length / 64 - 1 do
    for i = 0 to 15 do
      let o = (block * 64) + (i * 4) in
      w.(i) <-
        Int32.logor
          (Int32.shift_left (Int32.of_int (Char.code (Bytes.get padded o))) 24)
          (Int32.logor
             (Int32.shift_left
                (Int32.of_int (Char.code (Bytes.get padded (o + 1))))
                16)
             (Int32.logor
                (Int32.shift_left
                   (Int32.of_int (Char.code (Bytes.get padded (o + 2))))
                   8)
                (Int32.of_int (Char.code (Bytes.get padded (o + 3))))))
    done;
    for i = 16 to 63 do
      let s0 =
        Int32.logxor (rotr w.(i - 15) 7)
          (Int32.logxor (rotr w.(i - 15) 18)
             (Int32.shift_right_logical w.(i - 15) 3))
      in
      let s1 =
        Int32.logxor (rotr w.(i - 2) 17)
          (Int32.logxor (rotr w.(i - 2) 19)
             (Int32.shift_right_logical w.(i - 2) 10))
      in
      w.(i) <-
        Int32.add
          (Int32.add w.(i - 16) s0)
          (Int32.add w.(i - 7) s1)
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 = Int32.logxor (rotr !e 6) (Int32.logxor (rotr !e 11) (rotr !e 25)) in
      let ch =
        Int32.logxor (Int32.logand !e !f)
          (Int32.logand (Int32.lognot !e) !g)
      in
      let t1 =
        Int32.add !hh
          (Int32.add s1 (Int32.add ch (Int32.add k.(i) w.(i))))
      in
      let s0 = Int32.logxor (rotr !a 2) (Int32.logxor (rotr !a 13) (rotr !a 22)) in
      let maj =
        Int32.logxor (Int32.logand !a !b)
          (Int32.logxor (Int32.logand !a !c) (Int32.logand !b !c))
      in
      let t2 = Int32.add s0 maj in
      hh := !g;
      g := !f;
      f := !e;
      e := Int32.add !d t1;
      d := !c;
      c := !b;
      b := !a;
      a := Int32.add t1 t2
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e;
    h.(5) <- Int32.add h.(5) !f;
    h.(6) <- Int32.add h.(6) !g;
    h.(7) <- Int32.add h.(7) !hh
  done;
  let out = Bytes.create 32 in
  Array.iteri
    (fun i word ->
      for j = 0 to 3 do
        Bytes.set out
          ((i * 4) + j)
          (Char.chr
             (Int32.to_int
                (Int32.logand
                   (Int32.shift_right_logical word ((3 - j) * 8))
                   0xffl)))
      done)
    h;
  Bytes.to_string out

let hex_of_raw raw =
  let buf = Buffer.create (String.length raw * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) raw;
  Buffer.contents buf

let sha256_hex text = hex_of_raw (sha256_raw text)

let hmac_sha256 ~key message =
  let key = if String.length key > 64 then sha256_raw key else key in
  let key =
    key ^ String.make (64 - String.length key) '\000'
  in
  let xor_with byte =
    String.map (fun c -> Char.chr (Char.code c lxor byte)) key
  in
  sha256_raw (xor_with 0x5c ^ sha256_raw (xor_with 0x36 ^ message))

(* --- credentials and auth resolution (bedrock-auth.ts) --- *)

type credentials = {
  region : string;
  access_key_id : string;
  secret_access_key : string;
  session_token : string option;
}

let split_url url =
  let strip_scheme =
    match String.index_opt url ':' with
    | Some i
      when i + 2 < String.length url
           && String.sub url (i + 1) 2 = "//" ->
        String.sub url (i + 3) (String.length url - i - 3)
    | _ -> url
  in
  let host, rest =
    match String.index_opt strip_scheme '/' with
    | Some i ->
        ( String.sub strip_scheme 0 i,
          String.sub strip_scheme i (String.length strip_scheme - i) )
    | None -> (strip_scheme, "/")
  in
  match String.index_opt rest '?' with
  | Some i ->
      ( host,
        String.sub rest 0 i,
        String.sub rest (i + 1) (String.length rest - i - 1) )
  | None -> (host, rest, "")

let uri_encode ~keep_slash s =
  let buf = Buffer.create (String.length s) in
  let is_hex c =
    (c >= '0' && c <= '9') || (c >= 'A' && c <= 'F') || (c >= 'a' && c <= 'f')
  in
  let rec loop i =
    if i < String.length s then begin
      let c = s.[i] in
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf c;
          loop (i + 1)
      | '/' when keep_slash ->
          Buffer.add_char buf c;
          loop (i + 1)
      (* Already percent-encoded sequences (encodeURIComponent modelId)
         stay as written in the canonical URI. *)
      | '%'
        when i + 2 < String.length s && is_hex s.[i + 1] && is_hex s.[i + 2] ->
          Buffer.add_string buf (String.sub s i 3);
          loop (i + 3)
      | _ ->
          Printf.bprintf buf "%%%02X" (Char.code c);
          loop (i + 1)
    end
  in
  loop 0;
  Buffer.contents buf

let canonical_query query =
  if query = "" then ""
  else
    query |> String.split_on_char '&'
    |> List.map (fun pair ->
           match String.index_opt pair '=' with
           | Some i ->
               ( String.sub pair 0 i,
                 String.sub pair (i + 1) (String.length pair - i - 1) )
           | None -> (pair, ""))
    |> List.map (fun (k, v) ->
           (uri_encode ~keep_slash:false k, uri_encode ~keep_slash:false v))
    |> List.sort compare
    |> List.map (fun (k, v) -> k ^ "=" ^ v)
    |> String.concat "&"

(* Sign the exact body bytes. [datetime] is YYYYMMDDTHHMMSSZ.
   Returns the full header list including authorization, host,
   x-amz-date and x-amz-security-token when present. *)
let sign_request ?(meth = "POST") ?(service = "bedrock") ~url ~headers ~body
    ~credentials ~datetime () =
  let host, uri, query = split_url url in
  let date = String.sub datetime 0 8 in
  let headers =
    List.map
      (fun (k, v) -> (String.lowercase_ascii k, String.trim v))
      headers
  in
  let ensure name value headers =
    if List.mem_assoc name headers then headers else (name, value) :: headers
  in
  let headers = ensure "host" host headers in
  let headers = ensure "x-amz-date" datetime headers in
  let headers =
    match credentials.session_token with
    | Some token -> ensure "x-amz-security-token" token headers
    | None -> headers
  in
  let sorted = List.sort (fun (a, _) (b, _) -> compare a b) headers in
  let canonical_headers =
    sorted |> List.map (fun (k, v) -> k ^ ":" ^ v ^ "\n") |> String.concat ""
  in
  let signed_headers = sorted |> List.map fst |> String.concat ";" in
  let canonical_request =
    String.concat "\n"
      [
        meth;
        uri_encode ~keep_slash:true uri;
        canonical_query query;
        canonical_headers;
        signed_headers;
        sha256_hex body;
      ]
  in
  let scope =
    Printf.sprintf "%s/%s/%s/aws4_request" date credentials.region service
  in
  let string_to_sign =
    String.concat "\n"
      [ "AWS4-HMAC-SHA256"; datetime; scope; sha256_hex canonical_request ]
  in
  let k_date = hmac_sha256 ~key:("AWS4" ^ credentials.secret_access_key) date in
  let k_region = hmac_sha256 ~key:k_date credentials.region in
  let k_service = hmac_sha256 ~key:k_region service in
  let k_signing = hmac_sha256 ~key:k_service "aws4_request" in
  let signature = hex_of_raw (hmac_sha256 ~key:k_signing string_to_sign) in
  let authorization =
    Printf.sprintf
      "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
      credentials.access_key_id scope signed_headers signature
  in
  ("authorization", authorization) :: sorted
