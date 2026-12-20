(* Differential oracle for web_bundle: runs the real
   lib/web_bundle.ml and prints one line per case; the SLA
   harness mirrors it. The module is pure embedded data, so no
   filesystem fixtures are needed. *)
open Web_bundle

(* Render bytes [start, start+count) as ASCII: printable bytes
   (32..126) as-is except backslash (doubled); every other byte
   as \xNN with lowercase hex. Mirrors h_render in the harness. *)
let render s start count =
  let buf = Buffer.create (count * 2) in
  for i = start to start + count - 1 do
    let c = Char.code s.[i] in
    if c = 92 then Buffer.add_string buf "\\\\"
    else if c >= 32 && c < 127 then Buffer.add_char buf s.[i]
    else Buffer.add_string buf (Printf.sprintf "\\x%02x" c)
  done;
  Buffer.contents buf

let count_nl s =
  let n = ref 0 in
  String.iter (fun ch -> if ch = '\n' then incr n) s;
  !n

let find_sub hay needle =
  let hn = String.length hay and nn = String.length needle in
  if nn = 0 then 0
  else
    let found = ref (-1) in
    let i = ref 0 in
    while !found < 0 && !i + nn <= hn do
      if String.sub hay !i nn = needle then found := !i;
      incr i
    done;
    !found

let keys_for i =
  match i with
  | 0 ->
      [
        "--accent:#f59e0b";
        "@keyframes preload-slide";
        ".sidebar.open";
        "grid-template-columns:280px 1fr";
      ]
  | 1 ->
      [
        "const state = {";
        "function permissionDiffHtml";
        "session.execution.succeeded";
        "subscribeEvents();";
        "encodeURIComponent(sessionId)";
        "boot();";
      ]
  | _ -> []

let show_file i (path, content) =
  let n = String.length content in
  Printf.printf "f:%d:%s:len=%d:nl=%d\n" i path n (count_nl content);
  let flen =
    match String.index_opt content '\n' with Some k -> k | None -> n
  in
  Printf.printf "f:%d:first:%s\n" i (render content 0 flen);
  let lstart =
    match String.rindex_opt content '\n' with Some k -> k + 1 | None -> 0
  in
  Printf.printf "f:%d:last:%s\n" i (render content lstart (n - lstart));
  if n < 2048 then Printf.printf "f:%d:full:%s\n" i (render content 0 n)
  else begin
    let stride = if n >= 10000 then 2048 else 512 in
    let start = ref 0 in
    while !start < n do
      let cnt = min 48 (n - !start) in
      Printf.printf "f:%d:w%d:%s\n" i !start (render content !start cnt);
      start := !start + stride
    done;
    let tstart = max 0 (n - 48) in
    Printf.printf "f:%d:wt:%s\n" i (render content tstart (n - tstart));
    List.iteri
      (fun j needle ->
        Printf.printf "f:%d:k%d:%d:%s\n" i j (find_sub content needle)
          (render needle 0 (String.length needle)))
      (keys_for i)
  end

let () =
  Printf.printf "total=%d\n" total_bytes;
  Printf.printf "files=%d\n" (List.length files);
  let sum = List.fold_left (fun acc (_, c) -> acc + String.length c) 0 files in
  Printf.printf "sum=%d\n" sum;
  let uniq =
    List.fold_left
      (fun acc (i, (p, _)) ->
        let first =
          let rec go j = function
            | [] -> -1
            | (q, _) :: _ when q = p -> j
            | _ :: rest -> go (j + 1) rest
          in
          go 0 files
        in
        if first = i then acc + 1 else acc)
      0
      (List.mapi (fun i f -> (i, f)) files)
  in
  Printf.printf "uniq=%d\n" uniq;
  List.iteri show_file files;
  let lookup_cases =
    [
      "assets/app.css";
      "assets/app.js";
      "icons/icon.svg";
      "index.html";
      "manifest.webmanifest";
      "";
      "assets";
      "assets/app.css ";
      "ASSETS/APP.CSS";
      "/assets/app.js";
      "app.js";
      "index.htm";
    ]
  in
  List.iter
    (fun p ->
      match List.assoc_opt p files with
      | Some c -> Printf.printf "lk:%s=%d\n" p (String.length c)
      | None -> Printf.printf "lk:%s=none\n" p)
    lookup_cases
