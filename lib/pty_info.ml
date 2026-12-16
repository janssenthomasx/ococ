(* Pty.Info schema decode (schema/src/pty.ts, read as plain text):
   id is a PtyID (starts with "pty"), status is running|exited, pid
   and exitCode are NonNegativeInt -- pid 0 is accepted because
   Windows ConPTY assigns the pid asynchronously. *)

let decode value =
  let field key = Json.find key value in
  let string_field key =
    match field key with Some (Json.String s) -> Some s | _ -> None
  in
  let non_negative_int = function
    | Some json -> (
        match Json.as_int json with Some n when n >= 0 -> Some n | _ -> None)
    | None -> None
  in
  match
    ( string_field "id",
      string_field "title",
      string_field "command",
      field "args",
      string_field "cwd",
      string_field "status",
      non_negative_int (field "pid") )
  with
  | Some id, Some title, Some command, Some (Json.Array args), Some cwd,
    Some status, Some pid
    when String.length id >= 3
         && String.sub id 0 3 = "pty"
         && (status = "running" || status = "exited") -> (
      let args =
        List.fold_right
          (fun arg acc ->
            match (arg, acc) with
            | Json.String s, Some rest -> Some (s :: rest)
            | _ -> None)
          args (Some [])
      in
      let exit_code =
        match field "exitCode" with
        | None -> Some None
        | some -> Option.map Option.some (non_negative_int some)
      in
      match (args, exit_code) with
      | Some args, Some exit_code ->
          Ok
            {
              Pty.id;
              title;
              command;
              args;
              cwd;
              status;
              pid;
              exit_code;
            }
      | _ -> Error "Pty.Info: invalid args or exitCode")
  | _ -> Error "Pty.Info: invalid info"
