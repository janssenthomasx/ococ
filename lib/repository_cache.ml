(* repository-cache.ts: materializes a repository reference into
   the repos cache. A missing/stale/mismatched checkout clones; an
   existing one refreshes at most daily (the attempt timestamp is
   persisted in KV under repository-cache:<localPath>, legacy
   records with refreshedAt honored) unless forced. Concurrent
   ensures for one checkout serialize on a per-path lock, so one
   clones/refreshes and the rest observe cached. *)

type refresh = Daily | Forced | Never

type status = Cloned | Refreshed | Cached

type result = { status : status; local_path : string }

type error =
  | Invalid_branch of string
  | Clone_failed of string
  | Fetch_failed of string

let error_message = function
  | Invalid_branch message | Clone_failed message | Fetch_failed message ->
      message

let day_ms = 86_400_000.

let locks : (string, Mutex.t) Hashtbl.t = Hashtbl.create 16
let locks_guard = Mutex.create ()

let lock_for path =
  Mutex.lock locks_guard;
  let lock =
    match Hashtbl.find_opt locks path with
    | Some lock -> lock
    | None ->
        let lock = Mutex.create () in
        Hashtbl.replace locks path lock;
        lock
  in
  Mutex.unlock locks_guard;
  lock

let run_capture argv =
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process_env (List.hd argv) (Array.of_list argv)
      (Unix.environment ()) Unix.stdin out_w err_w
  in
  Unix.close out_w;
  Unix.close err_w;
  let read_all fd =
    let buf = Buffer.create 1024 in
    let chunk = Bytes.create 4096 in
    let rec loop () =
      match Unix.read fd chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | count ->
          Buffer.add_subbytes buf chunk 0 count;
          loop ()
    in
    loop ();
    Unix.close fd;
    Buffer.contents buf
  in
  let stdout = read_all out_r in
  let stderr = read_all err_r in
  let _, status = Unix.waitpid [] pid in
  let code =
    match status with
    | Unix.WEXITED code -> code
    | Unix.WSIGNALED signal -> 128 + signal
    | Unix.WSTOPPED signal -> 128 + signal
  in
  (code, stdout, stderr)

let git args = run_capture ("git" :: args)

let is_dir path = try Sys.is_directory path with Sys_error _ -> false

let rec remove_tree path =
  if is_dir path then begin
    Array.iter
      (fun name -> remove_tree (Filename.concat path name))
      (Sys.readdir path);
    Unix.rmdir path
  end
  else try Unix.unlink path with Unix.Unix_error _ -> ()

let mkdir_p path =
  let rec go dir =
    if dir = "" || dir = "/" || is_dir dir then ()
    else begin
      go (Filename.dirname dir);
      try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go path

(* A checkout is ours only when <path>/.git exists (an enclosing
   repository does not count) and origin matches the reference
   remote. *)
let checkout_origin local_path =
  if not (Sys.file_exists (Filename.concat local_path ".git")) then None
  else
    let code, stdout, _ =
      git [ "-C"; local_path; "config"; "--get"; "remote.origin.url" ]
    in
    if code = 0 then Some (String.trim stdout) else None

let ensure ~repos ~kv_get ~kv_set ?branch ?(refresh = Daily)
    ?(now_ms = fun () -> Unix.gettimeofday () *. 1000.)
    (reference : Repository.reference) =
  (match branch with
   | Some branch -> (
       try
         Repository.validate_branch branch;
         Ok ()
       with Repository.Invalid_branch (_, message) ->
         Error (Invalid_branch message))
   | None -> Ok ())
  |> function
  | Error _ as error -> error
  | Ok () ->
      let local_path = Repository.cache_path repos reference ?branch () in
      let lock = lock_for local_path in
      Mutex.lock lock;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock lock)
        (fun () ->
          let key = "repository-cache:" ^ local_path in
          let attempted_at () =
            match kv_get key with
            | Some json -> (
                match Json.find "attemptedAt" json with
                | Some (Json.Number text) -> float_of_string_opt text
                | _ -> None)
            | None -> None
          in
          let record_attempt () =
            kv_set key
              (Json.Object
                 [
                   ( "attemptedAt",
                     Json.Number
                       (Printf.sprintf "%.0f" (now_ms ())) );
                 ])
          in
          let clone () =
            remove_tree local_path;
            mkdir_p (Filename.dirname local_path);
            let args =
              [ "clone"; "--quiet" ]
              @ (match branch with
                 | Some branch -> [ "--branch"; branch ]
                 | None -> [])
              @ [ reference.remote; local_path ]
            in
            let code, _, stderr = git args in
            if code = 0 then begin
              record_attempt ();
              Ok { status = Cloned; local_path }
            end
            else
              Error
                (Clone_failed
                   (Printf.sprintf "Failed to clone %s: %s" reference.remote
                      (String.trim stderr)))
          in
          match checkout_origin local_path with
          | Some origin when origin = reference.remote -> (
              let due =
                match refresh with
                | Forced -> true
                | Never -> false
                | Daily -> (
                    match attempted_at () with
                    | None -> true
                    | Some attempted -> now_ms () -. attempted >= day_ms)
              in
              if not due then Ok { status = Cached; local_path }
              else begin
                record_attempt ();
                let code, _, stderr =
                  git
                    [
                      "-C";
                      local_path;
                      "fetch";
                      "--quiet";
                      "origin";
                    ]
                in
                if code <> 0 then
                  Error
                    (Fetch_failed
                       (Printf.sprintf "Failed to fetch %s: %s"
                          reference.remote (String.trim stderr)))
                else
                  let target =
                    match branch with
                    | Some branch -> "origin/" ^ branch
                    | None -> "origin/HEAD"
                  in
                  let code, _, stderr =
                    git
                      [
                        "-C";
                        local_path;
                        "reset";
                        "--quiet";
                        "--hard";
                        target;
                      ]
                  in
                  if code = 0 then Ok { status = Refreshed; local_path }
                  else
                    Error
                      (Fetch_failed
                         (Printf.sprintf "Failed to refresh %s: %s"
                            reference.remote (String.trim stderr)))
              end)
          | _ -> clone ())
