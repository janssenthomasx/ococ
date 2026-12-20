(* Simulated_provider stub: openai_url verbatim; stream scripted. *)
let openai_url = "https://api.openai.com/v1/chat/completions"

type t = unit

let kind = ref 0
let chunks : string list ref = ref []
let error_message = ref ""

let ensure_started () = ()

let stream_openai () ~url:_ ~body_text:_ ~on_chunk =
  if !kind = 1 then Error !error_message
  else begin
    List.iter on_chunk !chunks;
    Ok ()
  end
