open Ocaml_opencode_lib

(* par76: zstd/ffmpeg/rg dependency detection + gzip errors
   leaking into the UI (komodo). Detection checked PATH alone,
   while the original resolves tools with the global bin
   appended (util/which.ts), rg also via OPENCODE_RIPGREP_PATH
   and the downloaded bin/ripgrep/<version>/rg
   (ripgrep/binary.ts), ffmpeg via OPENCODE_FFMPEG_PATH; and
   gzip/zstd children inherited the terminal as stderr, so a
   compressor error line corrupted the TUI frame (the original
   compresses in-process). *)

let fresh_dir () =
  let file = Filename.temp_file "par76" "" in
  Sys.remove file;
  Unix.mkdir file 0o755;
  file

let make_tool dir name =
  let path = Filename.concat dir name in
  let oc = open_out path in
  output_string oc "#!/bin/sh\nexec /bin/cat\n";
  close_out oc;
  Unix.chmod path 0o755;
  path

let () =
  let empty_path = fresh_dir () in
  let bin = fresh_dir () in
  (* tools only in the global bin are detected (which appends it) *)
  ignore (make_tool bin "zstd");
  ignore (make_tool bin "ffmpeg");
  ignore (make_tool bin "rg");
  assert (Deps.present ~path:(Some empty_path) ~bin:(Some bin) "zstd");
  assert (Deps.present ~path:(Some empty_path) ~bin:(Some bin) "ffmpeg");
  assert (Deps.present ~path:(Some empty_path) ~bin:(Some bin) "rg");
  assert (not (Deps.present ~path:(Some empty_path) "zstd"));
  (* env overrides count, stale overrides do not *)
  let elsewhere = fresh_dir () in
  let ffmpeg = make_tool elsewhere "myffmpeg" in
  let getenv = function
    | "OPENCODE_FFMPEG_PATH" -> Some ffmpeg
    | "OPENCODE_RIPGREP_PATH" -> Some "/nonexistent/rg"
    | _ -> None
  in
  assert (Deps.present ~path:(Some empty_path) ~getenv:(Some getenv) "ffmpeg");
  assert (not (Deps.present ~path:(Some empty_path) ~getenv:(Some getenv) "rg"));
  (* downloaded rg under bin/ripgrep/<version>/rg is detected *)
  let bin2 = fresh_dir () in
  let root = Filename.concat bin2 "ripgrep" in
  Unix.mkdir root 0o755;
  let version = Filename.concat root "16.0.0" in
  Unix.mkdir version 0o755;
  ignore (make_tool version "rg");
  assert (Deps.present ~path:(Some empty_path) ~bin:(Some bin2) "rg");
  assert (Deps.downloaded_rg bin2 = Some (Filename.concat version "rg"));
  (* a directory named like the tool is not an executable *)
  let bin3 = fresh_dir () in
  Unix.mkdir (Filename.concat bin3 "rg") 0o755;
  assert (not (Deps.present ~path:(Some empty_path) ~bin:(Some bin3) "rg"));

  (* runtime resolution agrees: rg/ffmpeg/gzip/zstd found via
     the global bin with an empty PATH, stale env overrides fall
     back instead of shadowing *)
  let cache = fresh_dir () in
  let global_bin = Filename.concat (Filename.concat cache "opencode") "bin" in
  Unix.mkdir (Filename.concat cache "opencode") 0o755;
  Unix.mkdir global_bin 0o755;
  ignore (make_tool global_bin "rg");
  ignore (make_tool global_bin "ffmpeg");
  ignore (make_tool global_bin "gzip");
  ignore (make_tool global_bin "zstd");
  let saved =
    List.map
      (fun name -> (name, Sys.getenv_opt name))
      [ "PATH"; "XDG_CACHE_HOME"; "OPENCODE_RIPGREP_PATH";
        "OPENCODE_FFMPEG_PATH" ]
  in
  Unix.putenv "PATH" empty_path;
  Unix.putenv "XDG_CACHE_HOME" cache;
  Unix.putenv "OPENCODE_RIPGREP_PATH" "/nonexistent/rg";
  Unix.putenv "OPENCODE_FFMPEG_PATH" "/nonexistent/ffmpeg";
  assert (Tool_glob.find_rg () = Some (Filename.concat global_bin "rg"));
  assert (Image_resize.ffmpeg_path () = None);
  assert (not (Deps.present "ffmpeg"));
  Unix.putenv "OPENCODE_FFMPEG_PATH" "";
  assert (
    Image_resize.ffmpeg_path () = Some (Filename.concat global_bin "ffmpeg"));
  (* fake gzip/zstd are cat: roundtrip through bin resolution *)
  (match
     Ai_core.Request_encoding.compress "hello"
       (Some Ai_core.Request_encoding.Gzip)
   with
   | Some (Ai_core.Request_encoding.Gzip, "hello") -> ()
   | _ -> assert false);
  (match
     Ai_core.Request_encoding.compress "hello"
       (Some Ai_core.Request_encoding.Zstd)
   with
   | Some (Ai_core.Request_encoding.Zstd, "hello") -> ()
   | _ -> assert false);

  (* gzip error must not reach the terminal: real gzip on
     corrupt input, stderr captured at the fd level *)
  let path_dirs = "/usr/bin:/bin" in
  Unix.putenv "PATH" path_dirs;
  Unix.putenv "XDG_CACHE_HOME" (fresh_dir ());
  if Deps.present "gzip" then begin
    let read_end, write_end = Unix.pipe ~cloexec:true () in
    let saved_stderr = Unix.dup Unix.stderr in
    Unix.dup2 write_end Unix.stderr;
    Unix.close write_end;
    let result =
      Ai_core.Request_encoding.decompress Ai_core.Request_encoding.Gzip
        "not gzip data"
    in
    Unix.dup2 saved_stderr Unix.stderr;
    Unix.close saved_stderr;
    assert (result = None);
    Unix.set_nonblock read_end;
    let chunk = Bytes.create 4096 in
    let leaked =
      match Unix.read read_end chunk 0 (Bytes.length chunk) with
      | 0 -> ""
      | n -> Bytes.sub_string chunk 0 n
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ""
    in
    Unix.close read_end;
    assert (leaked = "")
  end;
  List.iter
    (fun (name, value) ->
      Unix.putenv name (Option.value value ~default:""))
    saved;
  print_endline "test_par76 ok"
