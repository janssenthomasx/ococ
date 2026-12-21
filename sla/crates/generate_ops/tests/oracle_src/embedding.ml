(* Embedding face: types verbatim from lib/embedding.ml;
   model constructors log their arguments and build the real
   record shapes for the fields generate_ops reads, vertex
   answers a scripted queue, and generate drives the caller's
   send closure through scripted calls. *)
type value =
  | Text of string
  | Media of {
      media_type : string;
      kind : string;
      data : string option;
      file_uri : string option;
      source_type : string;
    }
let text s = Text s
type error = {
  tag : string;
  operation : string option;
  provider : string option;
  route : string option;
  message : string;
}
let make_error ~tag ?operation ?provider ?route message =
  { tag; operation; provider; route; message }
type usage = { input_tokens : float option; total_tokens : float option }
type response = {
  embeddings : float list list;
  usage : usage option;
  native : Json.t option;
}
type model = {
  provider : string;
  metadata_key : string;
  model_id : string;
  api_name : string;
  base_url : string;
  path : string;
  auth_header : (string * string) option;
  headers : (string * string) list;
  body_defaults : Json.t option;
  max_values : int option;
}
type request = {
  model : model;
  values : value list;
  dimensions : int option;
  input_type : string option;
  native : Json.t option;
  http_body : Json.t option;
}
let request ~model ~values ?dimensions ?input_type ?native ?http_body () =
  { model; values; dimensions; input_type; native; http_body }
let render_model (m : model) =
  Printf.sprintf
    "provider=%s meta=%s model=%s api=%s base=%s path=%s auth=%s headers=[%s] body_defaults=%s max=%s"
    m.provider m.metadata_key m.model_id m.api_name m.base_url m.path
    (match m.auth_header with
     | None -> "-"
     | Some (k, v) -> k ^ "=" ^ v)
    (Host_log.pairs m.headers)
    (match m.body_defaults with None -> "-" | Some j -> Json.to_string j)
    (Host_log.opt_int m.max_values)
let openai_model ?(provider = "openai") ?metadata_key ?base_url ?api_key
    ?headers ?body_defaults model_id =
  let model =
    {
      provider;
      metadata_key = Option.value metadata_key ~default:provider;
      model_id;
      api_name = "openai-embeddings";
      base_url = Option.value base_url ~default:"https://api.openai.com/v1";
      path = "/embeddings";
      auth_header =
        Option.map (fun key -> ("authorization", "Bearer " ^ key)) api_key;
      headers = Option.value headers ~default:[];
      body_defaults;
      max_values = None;
    }
  in
  Host_log.add ("embedding openai_model " ^ render_model model);
  model
let google_model ?api_key ?headers ?body_defaults model_id =
  let model =
    {
      provider = "google";
      metadata_key = "google";
      model_id;
      api_name = "google-embed-content";
      base_url = "https://generativelanguage.googleapis.com/v1beta";
      path = "/models/" ^ model_id ^ ":batchEmbedContents";
      auth_header = Option.map (fun key -> ("x-goog-api-key", key)) api_key;
      headers = Option.value headers ~default:[];
      body_defaults;
      max_values = Some 100;
    }
  in
  Host_log.add ("embedding google_model " ^ render_model model);
  model
let vertex_queue : (model, error) result list ref = ref []
let vertex_model ?api_key ?access_token ?project ?location ?base_url model_id =
  Host_log.add
    (Printf.sprintf
       "embedding vertex_model model=%s api_key=%s access=%s project=%s location=%s base=%s"
       model_id (Host_log.opt api_key) (Host_log.opt access_token)
       (Host_log.opt project) (Host_log.opt location) (Host_log.opt base_url));
  match !vertex_queue with
  | result :: rest ->
      vertex_queue := rest;
      result
  | [] ->
      Ok
        {
          provider = "google-vertex";
          metadata_key = "google-vertex";
          model_id;
          api_name = "google-vertex-predict-embeddings";
          base_url =
            Option.value base_url
              ~default:"https://aiplatform.googleapis.com/v1";
          path = "/publishers/google/models/" ^ model_id ^ ":predict";
          auth_header =
            (match (access_token, api_key) with
             | Some token, _ -> Some ("authorization", "Bearer " ^ token)
             | None, Some key -> Some ("x-goog-api-key", key)
             | None, None -> None);
          headers = [];
          body_defaults = None;
          max_values = None;
        }
type script = {
  calls : (string * (string * string) list * Json.t) list;
  result : (response, error) result;
}
let queue : script list ref = ref []
let render_value = function
  | Text s -> "text:" ^ Host_log.escape s
  | Media m -> "media:" ^ m.media_type ^ ":" ^ m.kind
let generate ~send req =
  Host_log.add
    (Printf.sprintf
       "embedding generate model=[%s] values=[%s] dimensions=%s input_type=%s native=%s http_body=%s"
       (render_model req.model)
       (String.concat ";" (List.map render_value req.values))
       (Host_log.opt_int req.dimensions)
       (Host_log.opt req.input_type)
       (match req.native with None -> "-" | Some j -> Json.to_string j)
       (match req.http_body with None -> "-" | Some j -> Json.to_string j));
  match !queue with
  | [] -> Error (make_error ~tag:"InvalidRequest" "embedding not scripted")
  | script :: rest ->
      queue := rest;
      List.iter
        (fun (url, headers, body) ->
          match send url headers body with
          | Ok json ->
              Host_log.add ("embedding send ok " ^ Json.to_string json)
          | Error e ->
              Host_log.add
                (Printf.sprintf "embedding send err tag=%s message=%s" e.tag
                   e.message))
        script.calls;
      script.result
