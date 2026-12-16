(* ErrorSummary, mirroring core/src/util/error-summary.ts (read as
   plain text). Stacks are omitted; each entry keeps the
   classification and message of one error in the cause chain. *)

type error = {
  name : string option;
  tag : string option;
  message : string option;
  code : [ `String of string | `Number of float ] option;
  errno : float option;
  cause : error option;
  is_error : bool;
}

type entry = {
  type_ : string;
  message : string option;
  code : [ `String of string | `Number of float ] option;
  errno : float option;
}

let make ?name ?tag ?message ?code ?errno ?cause ?(is_error = true) () =
  { name; tag; message; code; errno; cause; is_error }

let from error =
  let rec loop seen acc count = function
    | None -> List.rev acc
    | Some error ->
        if count >= 8 || List.memq error seen then List.rev acc
        else
          let type_ =
            match error.tag with
            | Some tag -> tag
            | None -> (
                match error.name with
                | Some name -> name
                | None -> "unknown")
          in
          let entry =
            {
              type_;
              message =
                (match error.message with
                | Some "" | None -> None
                | some -> some);
              code = error.code;
              errno = error.errno;
            }
          in
          loop (error :: seen) (entry :: acc) (count + 1) error.cause
  in
  loop [] [] 0 error

let entry_json entry =
  let fields = [ ("type", Message.String entry.type_) ] in
  let fields =
    match entry.message with
    | Some message -> fields @ [ ("message", Message.String message) ]
    | None -> fields
  in
  let fields =
    match entry.code with
    | Some (`String code) -> fields @ [ ("code", Message.String code) ]
    | Some (`Number code) ->
        fields @ [ ("code", Message.Float code) ]
    | None -> fields
  in
  let fields =
    match entry.errno with
    | Some errno -> fields @ [ ("errno", Message.Float errno) ]
    | None -> fields
  in
  Message.Object fields

let to_json error = Message.Array (List.map entry_json (from error))
