(* Reference (core/src/reference.ts): named local/Git sources
   registered through State transforms. Listing derives each
   source's path (Git sources under the repository cache, invalid
   or local-file Git sources dropped), changes materialize Git
   references through the repository cache and publish
   reference.updated, and hourly polling runs only while a Git
   reference exists. The cache ensure, publish and timer are
   injected. *)

type source =
  | Local of {
      path : string;
      description : string option;
      hidden : bool option;
    }
  | Git of {
      repository : string;
      branch : string option;
      description : string option;
      hidden : bool option;
    }

type info = {
  name : string;
  path : string;
  description : string option;
  hidden : bool option;
  source : source;
}

let updated_event = "reference.updated"

type editor = {
  add : string -> source -> unit;
  remove : string -> unit;
  list : unit -> (string * source) list;
  get : string -> source option;
}

type ensure_input = {
  reference : Repository.reference;
  branch : string option;
  refresh : string; (* "daily" *)
}

type service = {
  state : ((string * source) list ref, editor) Plugin_transform.State.t;
  repos : string;
  ensure : ensure_input -> unit;
  publish : unit -> unit;
  schedule : int -> (unit -> unit) -> (unit -> unit);
  mutable polling_cancel : (unit -> unit) option;
}

let description_of = function
  | Local { description; _ } | Git { description; _ } -> description

let hidden_of = function
  | Local { hidden; _ } | Git { hidden; _ } -> hidden

let list_of repos sources =
  List.filter_map
    (fun (name, source) ->
      let info path =
        {
          name;
          path;
          description = description_of source;
          hidden = hidden_of source;
          source;
        }
      in
      match source with
      | Local { path; _ } -> Some (info path)
      | Git { repository; branch; _ } -> (
          match Repository.parse repository with
          | None -> None
          | Some reference ->
              if not (Repository.is_remote reference) then None
              else
                let branch_ok =
                  match branch with
                  | None -> true
                  | Some branch -> (
                      try
                        Repository.validate_branch branch;
                        true
                      with _ -> false)
                in
                if not branch_ok then None
                else
                  Some
                    (info
                       (Repository.cache_path repos reference ?branch ()))))
    sources

let source_to_json = function
  | Local { path; description; hidden } ->
      Json.Object
        ([ ("type", Json.String "local"); ("path", Json.String path) ]
        @ (match description with
          | None -> []
          | Some value -> [ ("description", Json.String value) ])
        @
        match hidden with
        | None -> []
        | Some value -> [ ("hidden", Json.Bool value) ])
  | Git { repository; branch; description; hidden } ->
      Json.Object
        ([ ("type", Json.String "git"); ("repository", Json.String repository) ]
        @ (match branch with
          | None -> []
          | Some value -> [ ("branch", Json.String value) ])
        @ (match description with
          | None -> []
          | Some value -> [ ("description", Json.String value) ])
        @
        match hidden with
        | None -> []
        | Some value -> [ ("hidden", Json.Bool value) ])

let infos_to_json infos =
  Json.Array
    (List.map
       (fun info ->
         Json.Object
           [
             ("name", Json.String info.name);
             ("path", Json.String info.path);
             ("source", source_to_json info.source);
           ])
       infos)

let make_service ~repos ~ensure ~publish ~schedule =
  let service_ref = ref None in
  let refresh sources =
    List.iter
      (fun info ->
        match info.source with
        | Local _ -> ()
        | Git { repository; branch; _ } -> (
            try
              ensure
                {
                  reference = Repository.parse_remote repository;
                  branch;
                  refresh = "daily";
                }
            with _ ->
              (* Materialization failures are logged, not fatal. *)
              ()))
      (list_of repos sources)
  in
  let rec sync_polling sources =
    match !service_ref with
    | None -> ()
    | Some service ->
        let has_git =
          List.exists
            (fun info ->
              match info.source with Git _ -> true | Local _ -> false)
            (list_of repos sources)
        in
        if has_git then begin
          if service.polling_cancel = None then
            service.polling_cancel <-
              Some
                (schedule (60 * 60 * 1000) (fun () ->
                     service.polling_cancel <- None;
                     refresh !(Plugin_transform.State.get service.state);
                     sync_polling !(Plugin_transform.State.get service.state)))
        end
        else begin
          match service.polling_cancel with
          | Some cancel ->
              service.polling_cancel <- None;
              cancel ()
          | None -> ()
        end
  in
  let notify =
    Plugin_transform.State.changes
      (fun sources -> infos_to_json (list_of repos !sources))
      (fun sources ->
        sync_polling !sources;
        refresh !sources;
        publish ())
  in
  let state =
    Plugin_transform.State.create ~name:"reference"
      ~initial:(fun () -> ref [])
      ~editor:(fun sources ->
        {
          add =
            (fun name source ->
              if List.mem_assoc name !sources then
                sources :=
                  List.map
                    (fun (key, value) ->
                      if key = name then (key, source) else (key, value))
                    !sources
              else sources := !sources @ [ (name, source) ]);
          remove =
            (fun name ->
              sources :=
                List.filter (fun (key, _) -> key <> name) !sources);
          list = (fun () -> !sources);
          get = (fun name -> List.assoc_opt name !sources);
        })
      ~notify ()
  in
  let service =
    { state; repos; ensure; publish; schedule; polling_cancel = None }
  in
  service_ref := Some service;
  service

(* Registers a transform for the owning scope. *)
let transform service update =
  ignore (Plugin_transform.State.transform service.state update : unit -> unit)

(* As [transform], returning the unregister function (scope
   close in the original). *)
let transform_scoped service update =
  Plugin_transform.State.transform service.state update

let reload service = Plugin_transform.State.reload service.state

let list service =
  list_of service.repos !(Plugin_transform.State.get service.state)
