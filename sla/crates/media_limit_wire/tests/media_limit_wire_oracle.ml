(* Differential oracle for the media_limit_wire crate: canonical
   lines from the OCaml originals (lib/media_limit_wire.ml +
   lib/media_limit.ml + lib/mime.ml). The Message module is the
   minimal type surface the wire pattern-matches on (shapes from
   lib/message.ml); bound_history / record_failure run the real
   service here and are recorded as G36 evidence only (the SLA
   side stubs the service). *)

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

let opt_esc = function Some s -> esc s | None -> "none"

let dump_source = function
  | Media_limit.Base64 d -> "b64:" ^ esc d
  | Media_limit.Bytes d -> "bytes:" ^ esc d
  | Media_limit.Remote -> "remote"

let dump_tc = function
  | Media_limit.Tool_text t -> "tt:" ^ esc t
  | Media_limit.Tool_file { uri; mime; name } ->
      Printf.sprintf "tf:%s|%s|%s" (esc uri) (esc mime) (opt_esc name)

let dump_part = function
  | Media_limit.Text t -> "text:" ^ esc t
  | Media_limit.Media { mime; name; source } ->
      Printf.sprintf "media:%s|%s|%s" (esc mime) (opt_esc name)
        (dump_source source)
  | Media_limit.Tool_result cs ->
      "tr:[" ^ String.concat "," (List.map dump_tc cs) ^ "]"

let dump_ml (m : Media_limit.message) =
  m.role ^ ":[" ^ String.concat "," (List.map dump_part m.content) ^ "]"

let rec dump_history_msg = function
  | Message.User { text; files } ->
      Printf.sprintf "user text=%s files=%s" (esc text)
        (match files with None -> "none" | Some fs -> string_of_int (List.length fs))
  | Message.Synthetic { text } -> "synthetic " ^ esc text
  | Message.System { text } -> "system " ^ esc text
  | Message.Assistant { content } ->
      "assistant ["
      ^ String.concat ","
          (List.map
             (function
               | Message.Text { text; _ } -> "text:" ^ esc text
               | Message.Tool { state = Message.Completed { content } } ->
                   "toolc:[" ^ String.concat "," (List.map dump_tc' content) ^ "]"
               | Message.Tool { state = Message.Error { content = Some content } } ->
                   "toole:[" ^ String.concat "," (List.map dump_tc' content) ^ "]"
               | Message.Tool _ -> "tool?"
               | Message.Reasoning { text } -> "reason:" ^ esc text
               | Message.Compaction_part _ -> "compact")
             content)
      ^ "]"
  | Message.Skill { text } -> "skill " ^ esc text
  | Message.Shell { command; output } ->
      Printf.sprintf "shell %s out=%s" (esc command)
        (match output with None -> "none" | Some o -> esc o.output)
  | Message.LocationSwitched { location } -> "loc " ^ esc location.directory
  (* the SLA HistMessage collapses these four (the wire treats
     them identically); canonicalize to one tag *)
  | Message.AgentSelected _ | Message.ModelSelected _ | Message.Idle _
  | Message.Compaction _ ->
      "other"

and dump_tc' = function
  | Message.ToolText { text } -> "tt:" ^ esc text
  | Message.ToolFile { uri; mime; name } ->
      Printf.sprintf "tf:%s|%s|%s" (esc uri) (esc mime) (opt_esc name)

let att fields = Message.Object fields

let history : Message.t list =
  [
    Message.User
      {
        text = "look at this";
        files =
          Some
            [
              att
                [
                  ("data", Message.String "aGVsbG8=");
                  ("mime", Message.String "image/png");
                  ("name", Message.String "pic.png");
                ];
              att [ ("mime", Message.String "application/pdf") ];
              att [ ("data", Message.String "x") ];
              Message.String "not-an-object";
              att
                [
                  ("mime", Message.String "audio/mpeg; codecs=mp3");
                  ("data", Message.String "AAAA");
                ];
            ];
      };
    Message.User { text = ""; files = None };
    Message.User { text = "plain"; files = Some [] };
    Message.Synthetic { text = "synth" };
    Message.System { text = "sys prompt" };
    Message.Assistant
      {
        content =
          [
            Message.Text { text = "answer"; native = None };
            Message.Tool
              {
                state =
                  Message.Completed
                    {
                      content =
                        [
                          Message.ToolText { text = "tool out" };
                          Message.ToolFile
                            {
                              uri = "data:image/png;base64,AAAA";
                              mime = "image/png";
                              name = Some "shot.png";
                            };
                        ];
                    };
              };
            Message.Tool
              {
                state =
                  Message.Error
                    { content = Some [ Message.ToolText { text = "err out" } ] };
              };
            Message.Tool { state = Message.Error { content = None } };
            Message.Tool { state = Message.Running };
            Message.Reasoning { text = "thinking" };
          ];
      };
    Message.Skill { text = "skill text" };
    Message.Shell { command = "ls -la"; output = Some { output = "file1" } };
    Message.Shell { command = "pwd"; output = None };
    Message.LocationSwitched { location = { directory = "/tmp/work" } };
    Message.AgentSelected 1;
    Message.ModelSelected 2;
    Message.Idle 3;
    Message.Compaction 4;
  ]

let bounded : Media_limit.message list =
  [
    {
      role = "user";
      content =
        [
          Media_limit.Text "look at this";
          Media_limit.Text "[This image was removed to reduce the request size and is no longer visible. Do not make claims about its contents from memory. If needed, retrieve it again with an available tool or ask the user to attach it again.]";
          Media_limit.Text "[This is fine]";
          Media_limit.Media
            { mime = "image/png"; name = None; source = Media_limit.Remote };
        ];
    };
    {
      role = "assistant";
      content =
        [
          Media_limit.Tool_result
            [
              Media_limit.Tool_text "[This PDF was removed to reduce the request size and is no longer available. Do not make claims about its contents from memory. If needed, read the file again or ask the user to attach it again.]";
              Media_limit.Tool_text "ordinary";
              Media_limit.Tool_file
                { uri = "https://x/y"; mime = "image/jpeg"; name = None };
            ];
        ];
    };
    { role = "user"; content = [] };
    { role = "user"; content = [ Media_limit.Text "[This " ] };
  ]

let measure_cases : Media_limit.message list list =
  [
    [];
    [
      {
        role = "user";
        content =
          [
            Media_limit.Media
              { mime = "image/png"; name = None; source = Media_limit.Base64 "abcd" };
            Media_limit.Media
              { mime = "IMAGE/JPEG; charset=x"; name = None; source = Media_limit.Bytes "abcde" };
            Media_limit.Media
              { mime = "application/pdf"; name = None; source = Media_limit.Remote };
            Media_limit.Media
              { mime = "text/plain"; name = None; source = Media_limit.Base64 "zzzz" };
            Media_limit.Media
              { mime = " video/mp4 "; name = None; source = Media_limit.Bytes "" };
            Media_limit.Media
              { mime = "audio/ogg"; name = None; source = Media_limit.Base64 "" };
          ];
      };
      {
        role = "assistant";
        content =
          [
            Media_limit.Tool_result
              [
                Media_limit.Tool_file
                  { uri = "data:image/png;base64,AAAA"; mime = "image/png"; name = None };
                Media_limit.Tool_file
                  { uri = "https://x/y.png"; mime = "image/png"; name = None };
                Media_limit.Tool_file
                  { uri = "data:text/plain,hi"; mime = "text/plain"; name = None };
                Media_limit.Tool_text "no media";
              ];
          ];
      };
    ];
  ]

let () =
  Printf.printf "MAX %d\n" Media_limit_wire.max_media_recoveries;
  List.iteri
    (fun i (p, m, b) ->
      Printf.printf "RT%d %s\n" i
        (esc (Media_limit_wire.route ~provider_id:p ~model_id:m ~base_url:b)))
    [ ("openai", "gpt-5", ""); ("a", "b", "https://api.test"); ("", "", "") ];
  List.iteri
    (fun i m ->
      Printf.printf "OH%d %s\n" i (dump_ml m))
    (Media_limit_wire.of_history history);
  List.iteri
    (fun i notes ->
      Printf.printf "RN%d [%s]\n" i (String.concat "|" (List.map esc notes)))
    (Media_limit_wire.removed_notes bounded);
  let appended =
    Media_limit_wire.append_notes history
      (Media_limit_wire.removed_notes
         (List.map
            (fun _ ->
              {
                Media_limit.role = "user";
                content =
                  [
                    Media_limit.Text "[This image was removed x]";
                    Media_limit.Text "[This PDF was removed y]";
                  ];
              })
            history))
  in
  List.iteri
    (fun i m -> Printf.printf "AN%d %s\n" i (dump_history_msg m))
    appended;
  List.iteri
    (fun i m -> Printf.printf "AN0-%d %s\n" i (dump_history_msg m))
    (Media_limit_wire.append_notes history
       (List.map (fun _ -> []) history));
  List.iteri
    (fun i msgs ->
      let counts, bytes = Media_limit.measure_media msgs in
      Printf.printf "MM%d img=%d pdf=%d vid=%d aud=%d bytes=%d\n" i counts.image
        counts.pdf counts.video counts.audio bytes)
    measure_cases;
  let counts, bytes = Media_limit_wire.measure_history history in
  Printf.printf "MH img=%d pdf=%d vid=%d aud=%d bytes=%d\n" counts.image
    counts.pdf counts.video counts.audio bytes;
  List.iteri
    (fun i t ->
      Printf.printf "IN%d %b\n" i (Media_limit_wire.is_removed_note t))
    [
      "[This image was removed";
      "[This ";
      "[This";
      "[Thisx";
      " [This image";
      "";
      "[This PDF was removed";
    ];
  List.iteri
    (fun i p ->
      Printf.printf "RC%d %b\n" i (Media_limit_wire.recoverable p))
    [ "media-limit"; "payload-too-large"; "other"; ""; "Media-Limit" ];
  (* G36 evidence: real service behavior, recorded not diffed. *)
  let bound, measured =
    Media_limit_wire.bound_history ~session_id:"s1"
      ~route:(Media_limit_wire.route ~provider_id:"p" ~model_id:"m" ~base_url:"")
      history
  in
  let counts, bytes = measured in
  Printf.printf "BH-EVIDENCE img=%d pdf=%d vid=%d aud=%d bytes=%d msgs=%d\n"
    counts.image counts.pdf counts.video counts.audio bytes (List.length bound)
