(* Provider_cohere face provider_media's cohere embed shapes
   read; generate_ops never reaches them (embedding goes
   through the scripted Embedding face), so these answer the
   empty shapes. *)
type embed_request = { model : string; texts : string list }
let embed_request ~model ~texts ?input_type:_ ?output_dimension:_ () =
  { model; texts }
type embed_error = { message : string }
let embed_body _request = Ok (Message.Object [])
type embed_result = {
  embeddings : float list list;
  input_tokens : float option;
}
let decode_embed _body =
  Ok { embeddings = []; input_tokens = None }
