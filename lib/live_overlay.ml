(* Live overlays for locally running assistant messages
   (core/src/session/runner/live-text.ts and live-tool-metadata.ts,
   read as plain text). Deltas/progress are only published as
   ephemeral events, so message reads overlay them onto the running
   parts; this keeps clients that load a session mid-stream from
   seeing an empty part or empty metadata. *)

module Live_text = struct
  let live : (string, string) Hashtbl.t = Hashtbl.create 16

  let set message_id text = Hashtbl.replace live message_id text

  let append message_id delta =
    match Hashtbl.find_opt live message_id with
    | None -> ()
    | Some text -> Hashtbl.replace live message_id (text ^ delta)

  let clear message_id = Hashtbl.remove live message_id

  let overlay message =
    match message with
    | Message.Assistant m -> (
        match Hashtbl.find_opt live m.base.id with
        | None -> message
        | Some text ->
            let index =
              let rec find position = function
                | [] -> -1
                | Message.Text _ :: rest ->
                    let later = find (position + 1) rest in
                    if later = -1 then position else later
                | _ :: rest -> find (position + 1) rest
              in
              find 0 m.content
            in
            if index = -1 then message
            else
              Message.Assistant
                {
                  m with
                  content =
                    List.mapi
                      (fun position part ->
                        if position = index then
                          match part with
                          | Message.Text t -> Message.Text { t with text }
                          | other -> other
                        else part)
                      m.content;
                })
    | _ -> message
end

module Live_tool_metadata = struct
  let live :
      (string, (string, (string * Message.json) list) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 16

  let set message_id call_id metadata =
    let calls =
      match Hashtbl.find_opt live message_id with
      | Some calls -> calls
      | None ->
          let calls = Hashtbl.create 4 in
          Hashtbl.replace live message_id calls;
          calls
    in
    Hashtbl.replace calls call_id metadata

  let clear ?call_id message_id =
    match call_id with
    | None -> Hashtbl.remove live message_id
    | Some call_id -> (
        match Hashtbl.find_opt live message_id with
        | None -> ()
        | Some calls ->
            Hashtbl.remove calls call_id;
            if Hashtbl.length calls = 0 then Hashtbl.remove live message_id)

  (* { ...state.metadata, ...metadata }: later keys win, first-seen
     key order kept, matching JS object spread. *)
  let merge base overlay =
    let merged =
      List.map
        (fun (key, value) ->
          (key, Option.value (List.assoc_opt key overlay) ~default:value))
        base
    in
    merged
    @ List.filter (fun (key, _) -> not (List.mem_assoc key base)) overlay

  let overlay message =
    match message with
    | Message.Assistant m -> (
        match Hashtbl.find_opt live m.base.id with
        | None -> message
        | Some calls ->
            Message.Assistant
              {
                m with
                content =
                  List.map
                    (fun part ->
                      match part with
                      | Message.Tool t -> (
                          match t.state with
                          | Message.Running state -> (
                              match Hashtbl.find_opt calls t.id with
                              | None -> part
                              | Some metadata ->
                                  Message.Tool
                                    {
                                      t with
                                      state =
                                        Message.Running
                                          {
                                            state with
                                            metadata =
                                              merge state.metadata metadata;
                                          };
                                    })
                          | _ -> part)
                      | other -> other)
                    m.content;
              })
    | _ -> message
end
