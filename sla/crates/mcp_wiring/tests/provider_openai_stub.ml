(* Provider_openai stub: only the tool record provider_tools
   builds. *)

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  async_ : bool option;
  native : Message.json option;
  freeform : Ai_freeform.format option;
}
