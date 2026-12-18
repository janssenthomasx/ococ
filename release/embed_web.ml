(* Regenerate lib/web_bundle.ml from the web/ bundle sources.

   Usage (from the repo root):  ocaml release/embed_web.ml

   The web UI is a dependency-free bundle (see web/README.md); it is
   embedded verbatim so `opencode serve` always has a complete UI
   with no sibling files and no runtime download. README.md is
   documentation, not an asset, and is excluded. *)

let read_file path =
  let channel = open_in_bin path in
  let length = in_channel_length channel in
  let body = really_input_string channel length in
  close_in channel;
  body

let rec collect root dir =
  Sys.readdir dir |> Array.to_list |> List.sort String.compare
  |> List.concat_map (fun name ->
         let path = Filename.concat dir name in
         if Sys.is_directory path then collect root path
         else if name = "README.md" then []
         else
           let key =
             let prefix = root ^ Filename.dir_sep in
             String.sub path (String.length prefix)
               (String.length path - String.length prefix)
           in
           [ (key, read_file path) ])

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i = i + m <= n && (String.sub haystack i m = needle || go (i + 1)) in
  go 0

let () =
  let root = if Array.length Sys.argv > 1 then Sys.argv.(1) else "web" in
  let out =
    if Array.length Sys.argv > 2 then Sys.argv.(2) else "lib/web_bundle.ml"
  in
  let files = collect root root in
  if not (List.mem_assoc "index.html" files) then
    failwith "web bundle has no index.html";
  List.iter
    (fun (key, body) ->
      if contains body "|webbundle}" || contains body "{webbundle|" then
        failwith ("web asset contains the quoted-string delimiter: " ^ key);
      (* The SVG xmlns namespace identifier is not a download. *)
      let body =
        let needle = "http://www.w3.org/2000/svg" in
        if contains body needle then
          let i =
            let rec go i =
              if String.sub body i (String.length needle) = needle then i
              else go (i + 1)
            in
            go 0
          in
          String.sub body 0 i
          ^ String.sub body (i + String.length needle)
              (String.length body - i - String.length needle)
        else body
      in
      if contains body "http://" || contains body "https://" then
        failwith ("web asset references an external URL (no runtime \
                   downloads allowed): " ^ key))
    files;
  let total = List.fold_left (fun acc (_, body) -> acc + String.length body) 0 files in
  let channel = open_out_bin out in
  let print = output_string channel in
  print
    "(* Embedded web UI bundle, generated from web/ by\n\
    \   release/embed_web.ml — do not edit by hand. Regenerate with:\n\
    \     ocaml release/embed_web.ml\n\
    \   Dependency-free HTML/CSS/JS (see web/README.md): the whole\n\
    \   bundle is tens of kilobytes, served same-origin by\n\
    \   Http_server.web_ui_response; nothing is downloaded at\n\
    \   runtime. An explicit OPENCODE_WEB_DIR bundle wins over\n\
    \   these bytes. *)\n\n";
  Printf.fprintf channel "let total_bytes = %d\n\n" total;
  print "let files : (string * string) list =\n  [\n";
  List.iter
    (fun (key, body) ->
      Printf.fprintf channel "    (%S, {webbundle|%s|webbundle});\n" key body)
    files;
  print "  ]\n";
  close_out channel;
  Printf.printf "embedded %d web assets (%d bytes) into %s\n"
    (List.length files) total out
