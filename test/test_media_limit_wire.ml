open Ocaml_opencode_lib

(* MediaLimit runner wiring: bound_history applies the default
   budgets and learned caps to Message.t history, record_failure
   learns from provider rejections, and the scattered sniffers now
   delegate to Mime. *)

let contains haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

let attachment ~mime ~data ~name =
  Message.Object
    [
      ("data", Message.String data);
      ("mime", Message.String mime);
      ( "source",
        Message.Object [ ("type", Message.String "inline") ] );
      ("name", Message.String name);
    ]

let user_with_files text files = Message.user ~files text

let route =
  Media_limit_wire.route ~provider_id:"wire-test" ~model_id:"m1"
    ~base_url:"https://example.invalid/v1"

let () =
  (* Small media passes through untouched, measured by base64 size. *)
  let history =
    [
      user_with_files "look"
        [ attachment ~mime:"image/png" ~data:"aGVsbG8=" ~name:"a.png" ];
    ]
  in
  let bounded, (counts, bytes) =
    Media_limit_wire.bound_history ~session_id:"ses_wire_small" ~route
      history
  in
  assert (counts.Media_limit.image = 1);
  assert (bytes = 8);
  assert (Message.text_of (List.hd bounded) = "look");

  (* Image budget: oldest images over 25 MiB inline are replaced
     with the removed note, newest kept. *)
  let big = String.make (14 * 1024 * 1024) 'A' in
  let history =
    [
      user_with_files "first"
        [ attachment ~mime:"image/png" ~data:big ~name:"old.png" ];
      user_with_files "second"
        [ attachment ~mime:"image/png" ~data:big ~name:"new.png" ];
    ]
  in
  let bounded, (counts, _bytes) =
    Media_limit_wire.bound_history ~session_id:"ses_wire_big" ~route history
  in
  assert (counts.Media_limit.image = 1);
  let first_text = Message.text_of (List.nth bounded 0) in
  assert (contains first_text "first");
  assert (contains first_text "[This image was removed");
  assert (Message.text_of (List.nth bounded 1) = "second");

  (* Learned count cap: a provider media-limit rejection records
     the cap and the next bound keeps only that many. *)
  let many =
    List.init 5 (fun i ->
        user_with_files
          (Printf.sprintf "img %d" i)
          [
            attachment ~mime:"image/png" ~data:"aGVsbG8="
              ~name:(Printf.sprintf "%d.png" i);
          ])
  in
  let _bounded, sent =
    Media_limit_wire.bound_history ~session_id:"ses_wire_cap" ~route many
  in
  assert ((fst sent).Media_limit.image = 5);
  let recorded =
    Media_limit_wire.record_failure ~session_id:"ses_wire_cap" ~route
      ~problem:"media-limit"
      ~message:"Too many images: maximum of 4 images per request" ~sent
  in
  assert recorded;
  let bounded, (counts, _bytes) =
    Media_limit_wire.bound_history ~session_id:"ses_wire_cap" ~route many
  in
  assert (counts.Media_limit.image = 3);
  assert (contains (Message.text_of (List.nth bounded 0)) "[This image");
  assert (Message.text_of (List.nth bounded 4) = "img 4");

  (* Payload-too-large tightens the byte budget for the session. *)
  let _bounded, sent =
    Media_limit_wire.bound_history ~session_id:"ses_wire_payload" ~route
      many
  in
  assert
    (Media_limit_wire.record_failure ~session_id:"ses_wire_payload" ~route
       ~problem:"payload-too-large" ~message:"request entity too large"
       ~sent);
  let _bounded, (_counts, bytes) =
    Media_limit_wire.bound_history ~session_id:"ses_wire_payload" ~route
      many
  in
  assert (bytes < snd sent);

  (* Other problems record nothing; clear_session drops caps. *)
  assert
    (not
       (Media_limit_wire.record_failure ~session_id:"ses_wire_cap" ~route
          ~problem:"rate-limit" ~message:"slow down" ~sent));
  (* Explicit per-request caps are shared per route, so clearing
     the session (compaction) does not drop them. *)
  Media_limit_wire.clear_session "ses_wire_cap";
  let _bounded, (counts, _bytes) =
    Media_limit_wire.bound_history ~session_id:"ses_wire_cap" ~route many
  in
  assert (counts.Media_limit.image = 3);

  (* Tool file media counts and is replaced by a note. *)
  let tool_history =
    [
      Message.assistant ~agent:"build"
        ~model:{ Message.id = "m1"; providerID = "wire-test"; variant = None }
        [
          Message.Tool
            {
              id = "call_1";
              name = "read";
              executed = None;
              native = None;
              state =
                Message.Completed
                  {
                    input = [];
                    content =
                      [
                        Message.ToolFile
                          {
                            uri = "data:image/png;base64," ^ big;
                            mime = "image/png";
                            name = Some "shot.png";
                          };
                        Message.ToolFile
                          {
                            uri = "data:image/png;base64," ^ big;
                            mime = "image/png";
                            name = Some "shot2.png";
                          };
                      ];
                    metadata = None;
                  };
              time_created = 0L;
              time_ran = None;
              time_completed = None;
            };
        ];
    ]
  in
  let bounded, (counts, _bytes) =
    Media_limit_wire.bound_history ~session_id:"ses_wire_tool" ~route
      tool_history
  in
  assert (counts.Media_limit.image = 1);
  assert (contains (Message.text_of (List.hd bounded)) "[This image");

  (* Mime delegation at the former scattered sniffers. *)
  assert (Migrations.detect_media_type "\x89PNG\r\n\x1a\n" = Some "image/png");
  assert (Migrations.detect_media_type "hello" = None);
  assert (Tool_read.media_mime "\xff\xd8\xff\xe0" = Some "image/jpeg");
  assert (Tool_read.media_mime "%PDF-1.7" = Some "application/pdf");
  (* detectMedia finds audio, and audioVideo keeps it as media. *)
  assert (Tool_read.media_mime "fLaC" = Some "audio/flac");
  (* A detected type outside MEDIA_MIMES/audioVideo stays binary. *)
  assert (Tool_read.media_mime "BM\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x28\x00\x00\x00" = None);
  assert (Run_cmd.mime_of_name "photo.JPG" = "image/jpeg");
  assert (Run_cmd.mime_of_name "clip.mp4" = "video/mp4");
  assert (Run_cmd.mime_of_name "data.bin" = "application/octet-stream");
  assert (
    Ai_core.Media.detect_media_type "\x89PNG\r\n\x1a\n" = Some "image/png");
  assert (
    Ai_core.Media.file_media_type "hello" "notes.md" = Some "text/markdown");

  print_endline "test_media_limit_wire ok"
