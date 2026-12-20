(* Verbatim copy of lib/project_id.ml. *)
(* Project ID resolution for the x-opencode-project header
   (core/src/project.ts): a git checkout is identified by
   sha1("git-remote:<host>/<path>") of its origin remote, else the
   cached id in <git-dir>/opencode, else sha1("directory:<dir>")
   of the resolved directory. Hash.fast is SHA-1 hex. *)

let sha1_hex text =
  let module I = Int32 in
  let ( +: ) = I.add in
  let ( ^: ) = I.logxor in
  let ( &: ) = I.logand in
  let ( |: ) = I.logor in
  let ( ~: ) = I.lognot in
  let rol x n = I.logor (I.shift_left x n) (I.shift_right_logical x (32 - n)) in
  let len = String.length text in
  let bitlen = Int64.mul (Int64.of_int len) 8L in
  let pad_len = (56 - ((len + 1) mod 64) + 64) mod 64 in
  let total = len + 1 + pad_len + 8 in
  let msg = Bytes.make total '\x00' in
  Bytes.blit_string text 0 msg 0 len;
  Bytes.set msg len '\x80';
  for i = 0 to 7 do
    Bytes.set msg (total - 1 - i)
      (Char.chr
         (Int64.to_int (Int64.logand (Int64.shift_right_logical bitlen (8 * i)) 0xffL)))
  done;
  let h =
    [|
      0x67452301l; 0xefcdab89l; 0x98badcfel; 0x10325476l; 0xc3d2e1f0l;
    |]
  in
  let w = Array.make 80 0l in
  for block = 0 to total / 64 - 1 do
    for i = 0 to 15 do
      let o = block * 64 + i * 4 in
      w.(i) <-
        I.logor
          (I.shift_left (I.of_int (Char.code (Bytes.get msg o))) 24)
          (I.logor
             (I.shift_left (I.of_int (Char.code (Bytes.get msg (o + 1)))) 16)
             (I.logor
                (I.shift_left (I.of_int (Char.code (Bytes.get msg (o + 2)))) 8)
                (I.of_int (Char.code (Bytes.get msg (o + 3))))))
    done;
    for i = 16 to 79 do
      w.(i) <- rol (w.(i - 3) ^: w.(i - 8) ^: w.(i - 14) ^: w.(i - 16)) 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
    let d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          ((!b &: !c) |: (~: !b &: !d), 0x5a827999l)
        else if i < 40 then (!b ^: !c ^: !d, 0x6ed9eba1l)
        else if i < 60 then
          ((!b &: !c) |: (!b &: !d) |: (!c &: !d), 0x8f1bbcdcl)
        else (!b ^: !c ^: !d, 0xca62c1d6l)
      in
      let tmp = rol !a 5 +: f +: !e +: k +: w.(i) in
      e := !d;
      d := !c;
      c := rol !b 30;
      b := !a;
      a := tmp
    done;
    h.(0) <- h.(0) +: !a;
    h.(1) <- h.(1) +: !b;
    h.(2) <- h.(2) +: !c;
    h.(3) <- h.(3) +: !d;
    h.(4) <- h.(4) +: !e
  done;
  let buf = Buffer.create 40 in
  Array.iter (fun x -> Buffer.add_string buf (Printf.sprintf "%08lx" x)) h;
  Buffer.contents buf

let read_file path =
  try
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    Some text
  with _ -> None

let trim = String.trim

(* project.ts url()/parts(): host lowercased, pathname without
   leading/trailing slashes or a trailing .git. *)
let normalize_remote value =
  let value = trim value in
  if value = "" then None
  else
    let parts host name =
      let name =
        let rec strip_leading s =
          if String.length s > 0 && s.[0] = '/' then
            strip_leading (String.sub s 1 (String.length s - 1))
          else s
        in
        let rec strip_trailing s =
          if String.length s > 0 && s.[String.length s - 1] = '/' then
            strip_trailing (String.sub s 0 (String.length s - 1))
          else s
        in
        let name = strip_trailing (strip_leading name) in
        let name =
          if
            String.length name >= 4
            && String.sub name (String.length name - 4) 4 = ".git"
          then strip_trailing (String.sub name 0 (String.length name - 4))
          else name
        in
        name
      in
      if host = "" || name = "" then None
      else Some (String.lowercase_ascii host ^ "/" ^ name)
    in
    match String.index_opt value ':' with
    | None -> None
    | Some colon -> (
        let scheme = String.sub value 0 colon in
        let rest =
          String.sub value (colon + 1) (String.length value - colon - 1)
        in
        if String.length rest >= 2 && String.sub rest 0 2 = "//" then
          if scheme = "file" then None
          else
            let authority_path =
              String.sub rest 2 (String.length rest - 2)
            in
            (match String.index_opt authority_path '/' with
             | None -> None
             | Some slash ->
                 let authority = String.sub authority_path 0 slash in
                 let host =
                   match String.rindex_opt authority '@' with
                   | Some at ->
                       String.sub authority (at + 1)
                         (String.length authority - at - 1)
                   | None -> authority
                 in
                 let host =
                   match String.index_opt host ':' with
                   | Some port -> String.sub host 0 port
                   | None -> host
                 in
                 parts host
                   (String.sub authority_path slash
                      (String.length authority_path - slash)))
        else
          (* scp-like [user@]host:path *)
          match String.rindex_opt scheme '@' with
          | Some at ->
              parts
                (String.sub scheme (at + 1) (String.length scheme - at - 1))
                rest
          | None -> parts scheme rest)

let origin_url git_dir =
  match read_file (Filename.concat git_dir "config") with
  | None -> None
  | Some text ->
      let lines = String.split_on_char '\n' text in
      let rec scan in_origin = function
        | [] -> None
        | line :: rest ->
            let line = trim line in
            if String.length line > 0 && line.[0] = '[' then
              scan (line = "[remote \"origin\"]") rest
            else if in_origin then
              match String.index_opt line '=' with
              | Some eq when trim (String.sub line 0 eq) = "url" ->
                  Some
                    (trim
                       (String.sub line (eq + 1)
                          (String.length line - eq - 1)))
              | _ -> scan in_origin rest
            else scan in_origin rest
      in
      scan false lines

let cached_id git_dir =
  match read_file (Filename.concat git_dir "opencode") with
  | None -> None
  | Some text ->
      let value = trim text in
      if value = "" then None else Some value

let rec find_marker directory =
  let git = Filename.concat directory ".git" in
  if Sys.file_exists git then Some (directory, git)
  else
    let parent = Filename.dirname directory in
    if parent = directory then None else find_marker parent

let git_dir_of directory =
  let directory =
    try Unix.realpath directory with _ -> directory
  in
  match find_marker directory with
  | None -> None
  | Some (root, git) ->
      Some
        ( root,
          if Sys.is_directory git then git
          else
            (* worktree/submodule: .git file with gitdir: <path> *)
            match read_file git with
            | Some text -> (
                let text = trim text in
                if String.length text > 8 && String.sub text 0 8 = "gitdir: "
                then
                  let path =
                    trim (String.sub text 8 (String.length text - 8))
                  in
                  if Filename.is_relative path then Filename.concat root path
                  else path
                else git)
            | None -> git )

(* Normalized origin remote as host/path (project detection for
   GitLab workflow discovery). *)
let origin_normalized directory =
  match git_dir_of directory with
  | None -> None
  | Some (_root, git_dir) ->
      Option.bind (origin_url git_dir) normalize_remote

let resolve directory =
  match git_dir_of directory with
  | Some (root, git_dir) ->
      (match Option.bind (origin_url git_dir) normalize_remote with
       | Some normalized -> sha1_hex ("git-remote:" ^ normalized)
       | None -> (
           match cached_id git_dir with
           | Some id -> id
           | None -> (
               (* No origin remote: the root commit identifies the
                  checkout (project.ts). *)
               let root_commit =
                 try
                   let ic =
                     Unix.open_process_in
                       (Printf.sprintf
                          "git -C %s rev-list --max-parents=0 HEAD \
                           2>/dev/null"
                          (Filename.quote root))
                   in
                   let line =
                     try trim (input_line ic) with End_of_file -> ""
                   in
                   ignore (Unix.close_process_in ic);
                   if String.length line = 40 then Some line else None
                 with _ -> None
               in
               match root_commit with
               | Some id -> id
               | None -> sha1_hex ("directory:" ^ root))))
  | None -> sha1_hex ("directory:" ^ directory)
