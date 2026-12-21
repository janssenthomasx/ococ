(* Scripted filesystem face for the migrations differential.
   The fact table is authoritative for stat / readdir / link /
   rename / unlink; file contents are materialized under
   [root] so the real migrations code's open_in_bin /
   open_out_bin / input paths run for real. Table paths are
   logical ("/data/..."); incoming real paths have the root
   prefix stripped. Mirrors the MigHost.fs table of the SLA
   port entry for entry. *)

type entry = {
  path : string;
  kind : int; (* 0 file, 1 dir *)
  content : string;
  mtime : float;
  size_override : int;
  stat_err : string;
  link_err : string;
  unlink_err : string;
  readonly : bool;
  unreadable : bool;
}

exception Fs_error of string

let root = ref ""
let table : entry list ref = ref []
let rename_fails : (string * string * string) list ref = ref []

let reset r =
  root := r;
  table := [];
  rename_fails := []

let logical p =
  let r = !root in
  let rl = String.length r in
  if String.length p >= rl && String.sub p 0 rl = r then
    String.sub p rl (String.length p - rl)
  else p

let real p = !root ^ p

let find path = List.find_opt (fun e -> e.path = path) !table

let put e =
  if List.exists (fun x -> x.path = e.path) !table then
    table := List.map (fun x -> if x.path = e.path then e else x) !table
  else table := !table @ [ e ]

let remove path = table := List.filter (fun e -> e.path <> path) !table

let add e = put e

let blank path kind content =
  {
    path;
    kind;
    content;
    mtime = 0.;
    size_override = -1;
    stat_err = "";
    link_err = "";
    unlink_err = "";
    readonly = false;
    unreadable = false;
  }

let add_file path content = add (blank path 0 content)
let add_dir path = add (blank path 1 "")

let shell cmd = ignore (Sys.command cmd)

let write_real path content =
  let oc = open_out_bin (real path) in
  output_string oc content;
  close_out oc

let read_real path =
  let ic = open_in_bin (real path) in
  let len = in_channel_length ic in
  let s = really_input_string ic len in
  close_in ic;
  s

let materialize () =
  shell ("chmod -R u+w " ^ !root ^ " 2>/dev/null; rm -rf " ^ !root);
  shell ("mkdir -p " ^ !root);
  List.iter
    (fun e ->
      if e.kind = 1 then shell ("mkdir -p " ^ real e.path)
      else begin
        let parent = Filename.dirname e.path in
        shell ("mkdir -p " ^ real parent);
        write_real e.path e.content
      end)
    !table;
  List.iter
    (fun e ->
      if e.kind = 1 && e.readonly then shell ("chmod 500 " ^ real e.path);
      if e.kind = 0 && e.unreadable then shell ("chmod 000 " ^ real e.path))
    !table

let stat path =
  let p = logical path in
  match find p with
  | None -> raise (Fs_error "ENOENT")
  | Some e ->
      if e.stat_err <> "" then raise (Fs_error e.stat_err);
      let size =
        if e.size_override >= 0 then e.size_override
        else String.length e.content
      in
      (size, e.mtime)

let readdir path =
  let p = logical path in
  match find p with
  | Some e when e.kind = 1 ->
      let prefix = if p = "" then "" else p ^ "/" in
      (* Filename.concat p "" = p ^ "/" for p <> ""; the SLA
         face uses mig_concat(dir, "") as the child prefix. *)
      let prefix =
        if p <> "" && p.[String.length p - 1] = '/' then p else prefix
      in
      let pl = String.length prefix in
      List.filter_map
        (fun e ->
          let ep = e.path in
          if String.length ep > pl && String.sub ep 0 pl = prefix then
            let rest = String.sub ep pl (String.length ep - pl) in
            if String.contains rest '/' then None else Some rest
          else None)
        !table
  | _ -> raise (Sys_error "readdir")

let link from_path to_path =
  let f = logical from_path and t = logical to_path in
  match find f with
  | None -> raise (Fs_error "ENOENT")
  | Some e ->
      if e.link_err <> "" then raise (Fs_error e.link_err);
      if e.kind <> 0 then raise (Fs_error "EPERM");
      if Option.is_some (find t) then raise (Fs_error "EEXIST");
      put { (blank t 0 e.content) with mtime = e.mtime };
      write_real t e.content

let rename from_path to_path =
  let f = logical from_path and t = logical to_path in
  (match
     List.find_opt (fun (a, b, _) -> a = f && b = t) !rename_fails
   with
   | Some (_, _, tag) -> raise (Fs_error tag)
   | None -> ());
  let entry =
    match find f with
    | Some e -> e
    | None ->
        (* A file created by the real copy_file path: sync the
           table from the materialized bytes. *)
        if Sys.file_exists (real f) && not (Sys.is_directory (real f))
        then begin
          let e = blank f 0 (read_real f) in
          put e;
          e
        end
        else raise (Fs_error "ENOENT")
  in
  remove f;
  put { (blank t entry.kind entry.content) with mtime = entry.mtime };
  (try Sys.rename (real f) (real t)
   with Sys_error _ ->
     write_real t entry.content;
     (try Sys.remove (real f) with Sys_error _ -> ()))

let unlink path =
  let p = logical path in
  match find p with
  | None -> raise (Fs_error "ENOENT")
  | Some e ->
      if e.unlink_err <> "" then raise (Fs_error e.unlink_err);
      if e.kind <> 0 then raise (Fs_error "EISDIR");
      remove p;
      (try Sys.remove (real p) with Sys_error _ -> ())

let entries () = !table
