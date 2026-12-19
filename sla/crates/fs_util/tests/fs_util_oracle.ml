let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let failure tag code : Fs_util.failure =
  { Fs_util.tag; code = Some code; method_ = "realPath"; path = "/x" }

let failure_none tag : Fs_util.failure =
  { Fs_util.tag; code = None; method_ = "realPath"; path = "/x" }

let () =
  let paths =
    [
      "/a/b/../c"; "/a/./b//c/"; "/"; "/../a"; "rel/path"; "../up"; "./x"; ""; "a/../../b";
      "/a/b/../../.."; "a//b///c"; ".";
    ]
  in
  List.iteri
    (fun i p -> Printf.printf "P%d in=%s out=%s\n" i (esc p) (esc (Fs_util.path_resolve p)))
    paths;
  let resolve_cases =
    [
      ("linux", "/a/b", Fs_util.Ok "/real/a/b");
      ("win32", "/A/B", Fs_util.Ok "/a/b");
      ("win32", "/A/B", Fs_util.Ok "/other");
      ("linux", "/A/B", Fs_util.Ok "/a/b");
      ("linux", "/denied/.agents", Fs_util.Failed (failure "PermissionDenied" "EACCES"));
      ("linux", "rel/x", Fs_util.Failed (failure "NotFound" "ENOENT"));
      ("linux", "/x", Fs_util.Failed (failure "Unknown" "EPERM"));
      ("linux", "/x", Fs_util.Failed (failure "Unknown" "EIO"));
      ("linux", "/x", Fs_util.Failed (failure_none "Other"));
    ]
  in
  List.iteri
    (fun i (platform, input, outcome) ->
      let out =
        try "ok:" ^ esc (Fs_util.resolve ~platform ~real_path:(fun _ -> outcome) input)
        with Failure msg -> "fatal:" ^ esc msg
      in
      Printf.printf "R%d plat=%s in=%s out=%s\n" i (esc platform) (esc input) out)
    resolve_cases;
  let read_cases =
    [
      Fs_util.Ok "text";
      Fs_util.Failed (failure "NotFound" "ENOENT");
      Fs_util.Failed (failure "PermissionDenied" "EACCES");
      Fs_util.Failed (failure "Unknown" "EPERM");
      Fs_util.Failed (failure "Unknown" "EIO");
    ]
  in
  List.iteri
    (fun i outcome ->
      let out =
        try
          match Fs_util.read_file_string_safe ~read_file:(fun _ -> outcome) "/x" with
          | Some s -> "some:" ^ esc s
          | None -> "none"
        with Failure msg -> "fatal:" ^ esc msg
      in
      Printf.printf "F%d out=%s\n" i out)
    read_cases;
  let b = function true -> "1" | false -> "0" in
  Printf.printf "M exists=%s,%s,%s dir=%s,%s,%s file=%s,%s,%s\n"
    (b (Fs_util.exists_safe ~exists:(fun _ -> Fs_util.Ok true) "/x"))
    (b (Fs_util.exists_safe ~exists:(fun _ -> Fs_util.Ok false) "/x"))
    (b (Fs_util.exists_safe ~exists:(fun _ -> Fs_util.Failed (failure "NotFound" "ENOENT")) "/x"))
    (b (Fs_util.is_dir ~stat:(fun _ -> Fs_util.Ok "Directory") "/x"))
    (b (Fs_util.is_dir ~stat:(fun _ -> Fs_util.Ok "File") "/x"))
    (b (Fs_util.is_dir ~stat:(fun _ -> Fs_util.Failed (failure "NotFound" "ENOENT")) "/x"))
    (b (Fs_util.is_file ~stat:(fun _ -> Fs_util.Ok "File") "/x"))
    (b (Fs_util.is_file ~stat:(fun _ -> Fs_util.Ok "Directory") "/x"))
    (b (Fs_util.is_file ~stat:(fun _ -> Fs_util.Failed (failure "Unknown" "EIO")) "/x"))
