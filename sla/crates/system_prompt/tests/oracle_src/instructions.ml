(* Face for lib/instructions.ml: the generic instruction-source
   surface lib/system_prompt.ml uses (observed_input, make_source,
   combine_sources), transcribed verbatim from
   lib/instructions.ml:1956-2031. The full module (discovery,
   skills, watchers) is not ported yet; this face carries the
   exact pure semantics of the used surface. *)
type observed = Observed_value of Json.t | Observed_unavailable | Observed_removed

type 'a observed_input =
  | Input_value of 'a
  | Input_unavailable
  | Input_removed

type instruction_source = {
  source_key : string;
  read : unit -> observed;
  initial : Json.t -> string option;
  changed : Json.t -> Json.t -> string option;
  removed : Json.t -> string option;
}

exception Duplicate_instruction_key of string
exception Instruction_initialization_blocked of string list
exception Empty_instruction_render of string * string

let require_instruction_text key kind text =
  if text = "" then raise (Empty_instruction_render (key, kind)) else text

(* [make_source] closes a typed definition into one source: [encode]
   turns the read value into canonical JSON, [decode] recovers it for
   rendering ([None] skips). *)
let make_source ~key ~encode ~decode ~read ~initial ~changed ?removed () =
  let initial_text value =
    require_instruction_text key "initial" (initial value)
  in
  {
    source_key = key;
    read =
      (fun () ->
        match read () with
        | Input_value value -> Observed_value (encode value)
        | Input_unavailable -> Observed_unavailable
        | Input_removed -> Observed_removed);
    initial =
      (fun value ->
        match decode value with
        | None -> None
        | Some decoded -> Some (initial_text decoded));
    changed =
      (fun previous current ->
        match decode current with
        | None -> None
        | Some after -> (
            match decode previous with
            | None -> Some (initial_text after)
            | Some before -> (
                match changed before after with
                | None -> None
                | Some text ->
                    Some (require_instruction_text key "changed" text))));
    removed =
      (fun previous ->
        match (decode previous, removed) with
        | Some decoded, Some render -> (
            match render decoded with
            | None -> None
            | Some text -> Some (require_instruction_text key "removed" text))
        | _ -> None);
  }

let combine_sources groups =
  let sources = List.concat groups in
  let seen = ref [] in
  List.iter
    (fun source ->
      if List.mem source.source_key !seen then
        raise (Duplicate_instruction_key source.source_key);
      seen := source.source_key :: !seen)
    sources;
  sources

