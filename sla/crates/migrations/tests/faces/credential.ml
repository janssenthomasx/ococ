(* Credential face: the value type and value_to_string of
   lib/credential.ml verbatim for the used surface, with
   create_id driven by a scripted counter replicating the
   credential crate's cr_create_id (the SLA port's
   Message.Identifier.ascending face). *)

type metadata = (string * Json.t) list

type value =
  | Key of { key : string; metadata : metadata option }
  | OAuth of {
      method_id : string;
      refresh : string;
      access : string;
      expires : int;
      metadata : metadata option;
    }
  | External of { method_id : string; metadata : metadata option }

let metadata_field = function
  | None -> []
  | Some fields -> [ ("metadata", Json.Object fields) ]

let value_to_json = function
  | Key { key; metadata } ->
      Json.Object
        ([ ("type", Json.String "key"); ("key", Json.String key) ]
        @ metadata_field metadata)
  | OAuth { method_id; refresh; access; expires; metadata } ->
      Json.Object
        ([
           ("type", Json.String "oauth");
           ("methodID", Json.String method_id);
           ("refresh", Json.String refresh);
           ("access", Json.String access);
           ("expires", Json.Number (string_of_int expires));
         ]
        @ metadata_field metadata)
  | External { method_id; metadata } ->
      Json.Object
        ([
           ("type", Json.String "external");
           ("methodID", Json.String method_id);
         ]
        @ metadata_field metadata)

let value_to_string value = Json.to_string (value_to_json value)

let counter = ref 0

let reset_counter () = counter := 0

let id_char i =
  String.make 1
    "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz".[i mod 62]

let create_id () =
  let c = !counter in
  counter := c + 1;
  let buf = Buffer.create 32 in
  Buffer.add_string buf "cred_";
  let x = Int64.mul (Int64.of_int c) 2654435761L in
  for i = 11 downto 0 do
    let nib =
      Int64.logand (Int64.shift_right_logical x (i * 4)) 15L
    in
    Buffer.add_string buf (id_char (Int64.to_int nib))
  done;
  let s =
    ref
      (Int64.add
         (Int64.mul (Int64.of_int c) 6364136223846793005L)
         1442695040888963407L)
  in
  for _ = 0 to 13 do
    s :=
      Int64.add (Int64.mul !s 6364136223846793005L) 1442695040888963407L;
    Buffer.add_string buf
      (id_char
         (Int64.to_int
            (Int64.rem (Int64.shift_right_logical !s 33) 62L)))
  done;
  Buffer.contents buf
