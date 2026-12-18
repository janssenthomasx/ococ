open Ocaml_opencode_lib

(* Ported from opencode core unit tests (read-only plain text):
   machine-x25519.test.ts, session-asset-extract.test.ts. *)

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let hex_decode s =
  String.init (String.length s / 2) (fun i ->
      Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))

let hex_encode s =
  String.concat ""
    (List.init (String.length s) (fun i ->
         Printf.sprintf "%02x" (Char.code s.[i])))

(* ---------- machine-x25519.test.ts ---------- *)

let () =
  let scalar_mult k u =
    X25519.scalar_mult (hex_decode k) (hex_decode u) |> hex_encode
  in
  (* RFC 7748 section 5.2 vectors *)
  check "x25519 rfc7748 vector 1"
    (scalar_mult "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4"
       "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c"
     = "c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552");
  (* top bit of u is set and must be ignored *)
  check "x25519 rfc7748 vector 2"
    (scalar_mult "4b66e9d4d1b4673c5ad22691957d6af5c11b6421e0ea01d42ca4169e7918ba0d"
       "e5210f12786811d3f4b7959d0538ae2c31dbe7106fc03c3efc4cd549c715a493"
     = "95cbde9476e8907d7aade45cb4b873f88b595a68799fa152e6f8f7647aac7957");
  (* iterated vector after 1 iteration *)
  check "x25519 iterated 1"
    (X25519.scalar_mult X25519.base_point X25519.base_point |> hex_encode
     = "422c8e7a6227d7bca1350b3e2bb7279f7897b87bb6854b783c60e80311ae3079");
  (* RFC 7748 section 6.1 Diffie-Hellman *)
  let alice = hex_decode "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a" in
  let bob = hex_decode "5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb" in
  let alice_public = X25519.derive_public_key alice in
  let bob_public = X25519.derive_public_key bob in
  check "x25519 alice public"
    (hex_encode alice_public
     = "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a");
  check "x25519 bob public"
    (hex_encode bob_public
     = "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f");
  let shared = "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742" in
  check "x25519 shared alice"
    (hex_encode (X25519.scalar_mult alice bob_public) = shared);
  check "x25519 shared bob"
    (hex_encode (X25519.scalar_mult bob alice_public) = shared);
  (* agreement: DH symmetry on deterministic pseudo-random keys
     (the original compares against the runtime on 64 random pairs) *)
  let rng = Random.State.make [| 7748 |] in
  for _ = 1 to 16 do
    let local = String.init 32 (fun _ -> Char.chr (Random.State.int rng 256)) in
    let remote = String.init 32 (fun _ -> Char.chr (Random.State.int rng 256)) in
    check "x25519 dh symmetry"
      (X25519.scalar_mult local (X25519.derive_public_key remote)
       = X25519.scalar_mult remote (X25519.derive_public_key local))
  done;
  (* low-order points give all zeros *)
  let low_order =
    [
      String.make 32 '\000';
      hex_decode "0100000000000000000000000000000000000000000000000000000000000000";
      hex_decode "e0eb7a7c3b41b8ae1656e3faf19fc46ada098deb9c32b1fd866205165f49b800";
      hex_decode "5f9c95bca3508c24b1d0b1559c83ef5b04445cc4581c8e86d8224eddd09f1157";
      hex_decode "ecffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f";
      hex_decode "edffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f";
      hex_decode "eeffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f";
    ]
  in
  List.iter
    (fun point ->
      check "x25519 low order zero"
        (X25519.scalar_mult alice point = String.make 32 '\000'))
    low_order;
  (* never writes to its inputs (strings are immutable; copies equal) *)
  let k = alice and u = bob_public in
  ignore (X25519.scalar_mult k u);
  check "x25519 inputs unchanged" (k = alice && u = bob_public);
  (* RangeError on non-32-byte keys *)
  List.iter
    (fun length ->
      let bad = String.make length '\001' in
      let raises f =
        try
          ignore (f ());
          false
        with Invalid_argument _ -> true
      in
      check "x25519 derive length" (raises (fun () -> X25519.derive_public_key bad));
      check "x25519 scalar length"
        (raises (fun () -> X25519.scalar_mult bad alice));
      check "x25519 u length"
        (raises (fun () -> X25519.scalar_mult alice bad)))
    [ 0; 1; 16; 31; 33 ]

(* ---------- session-asset-extract.test.ts ---------- *)

let png =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="

let base ?metadata id =
  { Message.id; metadata; time_created = 100L }

let user_message ?metadata ~files text =
  Message.User
    { base = base ?metadata "msg_u"; text; files = Some files; agents = None; skills = None }

let file_json ~data ~mime ~uri =
  Message.Object
    [
      ("data", Message.String data);
      ("mime", Message.String mime);
      ( "source",
        Message.Object
          [ ("type", Message.String "uri"); ("uri", Message.String uri) ] );
    ]

let tool_call id name input content =
  Message.Tool
    {
      id;
      name;
      executed = Some true;
      native = None;
      state =
        (match content with
         | Some content ->
             Message.Completed { input; content; metadata = None }
         | None ->
             Message.Running { input; metadata = []; data = None });
      time_created = 110L;
      time_ran = None;
      time_completed = None;
    }

let reply content =
  Message.Assistant
    {
      base = base "msg_r";
      agent = "build";
      model = { Message.id = "test"; providerID = "test"; variant = None };
      credentialID = None;
      content;
      finish = Some "stop";
      rawFinish = None;
      cost = None;
      tokens = None;
      error = None;
      time_first_token = None;
      time_streamed = None;
      snapshot = None;
      native = None;
      retry = None;
      time_completed = Some 120L;
    }

let candidates drafts =
  List.map (fun d -> d.Session_asset.candidates) drafts

let () =
  (* reads a Windows server's file: URLs as its own paths *)
  let drafts =
    Session_asset.extract
      (user_message
         ~files:
           [ file_json ~data:png ~mime:"image/png"
               ~uri:"file:///C:/proj/out/a.png" ]
         "Look")
      "C:\\proj"
  in
  check "asset windows file url"
    (candidates drafts = [ Some [ "C:\\proj\\out\\a.png" ] ]);
  (* environment home for tool paths, never roots machine path *)
  let written path =
    tool_call path "write"
      [ ("path", Message.String path) ]
      (Some [ Message.ToolText { text = "done" } ])
  in
  let message = reply [ written "~/report.rtf"; written "gpu:/out/report.rtf" ] in
  check "asset home tool path"
    (candidates
       (Session_asset.extract ~home:"/home/user" message "/project")
     = [ Some [ "/home/user/report.rtf" ] ]);
  check "asset no home no drafts"
    (Session_asset.extract message "/project" = []);
  (* malformed media: URI names nothing *)
  let hash = String.make 64 'a' in
  let image uri = Message.ToolFile { uri; mime = "image/png"; name = None } in
  let drafts =
    Session_asset.extract
      (reply
         [
           tool_call "call_a" "render" []
             (Some [ image "media:oops"; image ("media:" ^ hash) ]);
         ])
      "/proj"
  in
  check "asset malformed media"
    (List.map (fun d -> (d.Session_asset.slot, d.Session_asset.hash)) drafts
     = [ ("tool:call_a:1", Some hash) ]);
  (* positions stable while parallel calls complete out of order *)
  let shown = image ("data:image/png;base64," ^ png) in
  let text_part = Message.Text { text = "See `a.png`"; native = None } in
  let positions content =
    List.map
      (fun d -> (d.Session_asset.slot, d.Session_asset.position))
      (Session_asset.extract (reply content) "/proj")
  in
  let first =
    positions
      [
        tool_call "c1" "render" [] None;
        tool_call "c2" "render" [] (Some [ shown ]);
        text_part;
      ]
  in
  let both =
    positions
      [
        tool_call "c1" "render" [] (Some [ shown ]);
        tool_call "c2" "render" [] (Some [ shown ]);
        text_part;
      ]
  in
  let pos slot list = List.assoc slot list in
  check "asset position c2 stable" (pos "tool:c2:0" both = pos "tool:c2:0" first);
  check "asset position text stable"
    (pos "text:0:0" both = pos "text:0:0" first);
  check "asset position order"
    (pos "tool:c1:0" both < pos "tool:c2:0" both
     && pos "tool:c2:0" both < pos "text:0:0" both);
  (* no path on another host unless the session folder is there *)
  let share = "file:////evil/share/a.png" in
  let metadata =
    [
      ( "attachments",
        Message.Array
          [
            Message.Object
              [
                ("name", Message.String "a.png");
                ("mime", Message.String "image/png");
                ("path", Message.String "\\\\evil\\share\\a.png");
              ];
            Message.Object
              [
                ("name", Message.String "b.png");
                ("mime", Message.String "image/png");
                ("path", Message.String "out\\b.png");
              ];
          ] );
    ]
  in
  let user =
    user_message ~metadata
      ~files:[ file_json ~data:png ~mime:"image/png" ~uri:share ]
      "Look"
  in
  let slot_candidates message directory =
    List.map
      (fun d -> (d.Session_asset.slot, d.Session_asset.candidates))
      (Session_asset.extract message directory)
  in
  check "asset other host windows"
    (slot_candidates user "C:\\proj"
     = [
         ("file:0", None);
         ("attachment:1", Some [ "C:\\proj\\out\\b.png" ]);
       ]);
  check "asset other host unc session"
    (slot_candidates user "\\\\nas\\share\\proj"
     = [
         ("file:0", None);
         ("attachment:1", Some [ "\\\\nas\\share\\proj\\out\\b.png" ]);
       ]);
  check "asset posix root session"
    (slot_candidates user "/"
     = [
         ("file:0", Some [ "/evil/share/a.png" ]);
         ("attachment:1", Some [ "/out\\b.png" ]);
       ]);
  check "asset other host tool and text"
    (Session_asset.extract
       (reply
          [
            tool_call "call_a" "render" [] (Some [ image share ]);
            Message.Text
              { text = "At \\\\evil\\share\\c.png"; native = None };
          ])
       "C:\\proj"
     = []);
  let notice text =
    Message.Synthetic
      {
        base =
          base
            ~metadata:
              [
                ("source", Message.String "generate_image");
                ("state", Message.String "completed");
              ]
            "msg_n";
        text;
        description = None;
      }
  in
  check "asset notice other host"
    (Session_asset.extract
       (notice
          "Image request finished. Saved image: //evil/share/d.png (test/image).")
       "/proj"
     = []);
  (* every file a generated-image notice saved *)
  let saved text =
    candidates (Session_asset.extract (notice text) "/proj")
  in
  check "asset notice two images"
    (saved
       "Image request finished. Saved 2 images: /o/a.png, /o/b (1).png (test/image).\nUse the read tool on these paths to view the images."
     = [ Some [ "/o/a.png" ]; Some [ "/o/b (1).png" ] ]);
  check "asset notice stopped early"
    (saved
       "Saved 1 of 2 images: /o/a.png (test/image); stopped at /o/b.png: disk full (28)."
     = [ Some [ "/o/a.png" ] ]);
  check "asset notice copy name"
    (saved "Image request finished. Saved image: /o/c (copy).png (test/image)."
     = [ Some [ "/o/c (copy).png" ] ]);
  (* document name taken for the media the notice says it saved *)
  check "asset notice pdf as image"
    (List.map
       (fun d -> (d.Session_asset.type_, d.Session_asset.mime))
       (Session_asset.extract
          (notice "Image request finished. Saved image: /o/a.pdf (test/image).")
          "/proj")
     = [ ("image", "image/png") ])

let () = print_endline "test_ut_core12 ok"
