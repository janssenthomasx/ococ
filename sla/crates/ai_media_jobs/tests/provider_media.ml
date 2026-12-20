(* Verbatim stub of the Provider_media surface ai_media_jobs
   reads (route record + merge), extracted from
   lib/provider_media.ml for the oracle build. *)

type kind = Image | Speech | Transcription | Embedding | Decision

let kind_name = function
  | Image -> "image"
  | Speech -> "speech"
  | Transcription -> "transcription"
  | Embedding -> "embedding"
  | Decision -> "decision"


type route = {
  id : string;
  name : string;
  provider : string;
  kind : kind;
  base_url : string option;
  path : string; (* may contain {model} / {voice} placeholders *)
  edit_path : string option;
  queued : bool; (* job-polled routes *)
  streaming : bool;
}

(* mergeJsonRecords (schema/options.ts): later records win, nested
   records merge recursively, arrays/primitives/null replace. *)
let rec merge base overlay =
  match (base, overlay) with
  | Json.Object xs, Json.Object ys ->
      Json.Object
        (List.fold_left
           (fun acc (k, v) ->
             match List.assoc_opt k acc with
             | Some (Json.Object _ as existing) -> (
                 match v with
                 | Json.Object _ ->
                     List.map
                       (fun (k', v') ->
                         if k' = k then (k, merge existing v) else (k', v'))
                       acc
                 | _ ->
                     List.map
                       (fun (k', v') -> if k' = k then (k, v) else (k', v'))
                       acc)
             | Some _ ->
                 List.map
                   (fun (k', v') -> if k' = k then (k, v) else (k', v'))
                   acc
             | None -> acc @ [ (k, v) ])
           xs ys)
  | _, Json.Object _ -> overlay
  | _ -> base
