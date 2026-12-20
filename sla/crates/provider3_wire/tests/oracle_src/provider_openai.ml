(* Stub of lib/provider_openai.ml: the tool record and make_tool
   verbatim (the full module is the OpenAI Chat adapter). *)

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  async_ : bool option;
  native : Message.json option;
  freeform : Ai_freeform.format option;
}

let make_tool ~name ~description ~input_schema ?async_ ?native ?freeform () =
  { name; description; input_schema; async_; native; freeform }
