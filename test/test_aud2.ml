open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let allow _ = true
let allow_bash _ = Ok ()

let write_lines path count line_of =
  let oc = open_out_bin path in
  for i = 1 to count do
    output_string oc (line_of i);
    output_char oc '\n'
  done;
  close_out oc

let () =
  let dir = Filename.temp_file "aud2" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  (* --- read: many lines, page near the end (no stack overflow,
     no whole-file read) --- *)
  write_lines (dir ^ "/big.txt") 300_000 (fun i -> Printf.sprintf "line %d" i);
  let read path offset limit =
    Tool_read.execute ~cwd:dir ~authorize:allow { path; offset; limit }
  in
  (match read "big.txt" (Some 299_999) (Some 2) with
   | Ok { output = Tool_read.Text { content; offset; next; _ }; _ } ->
       assert (content = "line 299999\nline 300000");
       assert (offset = 299_999 && next = None)
   | _ -> assert false);
  (* First page stops early and reports the next offset. *)
  (match read "big.txt" (Some 1) (Some 3) with
   | Ok { output = Tool_read.Text { content; next; _ }; truncated; _ } ->
       assert (content = "line 1\nline 2\nline 3");
       assert (next = Some 4 && truncated)
   | _ -> assert false);
  (* Negative offset counts then seeks. *)
  (match read "big.txt" (Some (-2)) None with
   | Ok { output = Tool_read.Text { content; offset; _ }; _ } ->
       assert (content = "line 299999\nline 300000" && offset = 299_999)
   | _ -> assert false);
  (* Past-end offset returns the tail via the ring offsets. *)
  (match read "big.txt" (Some 999_999) (Some 2) with
   | Ok { output = Tool_read.Text { content; offset; _ }; _ } ->
       assert (content = "line 299999\nline 300000" && offset = 299_999)
   | _ -> assert false);
  (match read "big.txt" (Some 300_001) None with
   | Ok { output = Tool_read.Text { content; offset; line_count; _ }; _ } ->
       assert (offset = 299_901 && line_count = 100);
       assert (contains content "line 300000")
   | _ -> assert false);
  (* Oversized single line: excerpt only, next points past it. *)
  let oc = open_out_bin (dir ^ "/wide.txt") in
  output_string oc "short\n";
  output_string oc (String.make 200_000 'x');
  output_string oc "\nafter\n";
  close_out oc;
  (match read "wide.txt" (Some 2) None with
   | Ok
       {
         output =
           Tool_read.Text { oversized = Some o; next; offset; _ };
         _;
       } ->
       assert (o.line = 2 && o.bytes = 200_000 && offset = 2);
       assert (String.length o.excerpt = 2_000);
       assert (next = Some 3)
   | _ -> assert false);
  (* Oversized line after collected lines ends the page instead. *)
  (match read "wide.txt" (Some 1) None with
   | Ok { output = Tool_read.Text { content; next; oversized; _ }; _ } ->
       assert (content = "short" && next = Some 2 && oversized = None)
   | _ -> assert false);
  (* CRLF stripping and small whole-file raw content preserved. *)
  let oc = open_out_bin (dir ^ "/crlf.txt") in
  output_string oc "one\r\ntwo\r\n";
  close_out oc;
  (match read "crlf.txt" None None with
   | Ok { output = Tool_read.Text { content; _ }; _ } ->
       assert (content = "one\r\ntwo\r\n")
   | _ -> assert false);
  (match read "crlf.txt" (Some 1) (Some 2) with
   | Ok { output = Tool_read.Text { content; _ }; _ } ->
       assert (content = "one\ntwo")
   | _ -> assert false);
  (* --- edit diff: large file, one changed line in the middle.
     Common prefix/suffix trimming keeps this linear. --- *)
  let before =
    let buf = Buffer.create 1_000_000 in
    for i = 1 to 50_000 do
      Buffer.add_string buf (Printf.sprintf "line %d\n" i)
    done;
    Buffer.contents buf
  in
  let after =
    let buf = Buffer.create 1_000_000 in
    for i = 1 to 50_000 do
      Buffer.add_string buf
        (if i = 25_000 then "changed\n" else Printf.sprintf "line %d\n" i)
    done;
    Buffer.contents buf
  in
  let diff = Tool_edit.file_diff "big.txt" before after in
  assert (diff.additions = 1 && diff.deletions = 1);
  assert (contains diff.patch "-line 25000\n+changed\n");
  assert (String.length diff.patch < 2_000);
  (* Completely different middles past the product threshold fall
     back to remove-all/add-all with exact counts, no matrix. *)
  let before2 =
    let buf = Buffer.create 200_000 in
    for i = 1 to 5_000 do
      Buffer.add_string buf (Printf.sprintf "a %d\n" i)
    done;
    Buffer.contents buf
  in
  let after2 =
    let buf = Buffer.create 200_000 in
    for i = 1 to 5_000 do
      Buffer.add_string buf (Printf.sprintf "b %d\n" i)
    done;
    Buffer.contents buf
  in
  let diff2 = Tool_edit.file_diff "x.txt" before2 after2 in
  assert (diff2.additions = 5_000 && diff2.deletions = 5_000);
  (* Hirschberg ops are a valid minimal diff on a shuffled case. *)
  let ops =
    Tool_edit.diff_ops
      [ "a\n"; "b\n"; "c\n"; "d\n"; "e\n" ]
      [ "b\n"; "x\n"; "d\n"; "a\n"; "e\n" ]
  in
  let rebuilt =
    List.fold_left
      (fun acc op ->
        match op with
        | Tool_edit.Keep line | Tool_edit.Add line -> acc ^ line
        | Tool_edit.Remove _ -> acc)
      "" ops
  in
  assert (rebuilt = "b\nx\nd\na\ne\n");
  let removed =
    List.fold_left
      (fun acc op ->
        match op with
        | Tool_edit.Keep line | Tool_edit.Remove line -> acc ^ line
        | Tool_edit.Add _ -> acc)
      "" ops
  in
  assert (removed = "a\nb\nc\nd\ne\n");
  (* --- bash: truncate_file matches truncate_output, head/tail
     only, full output stays on disk --- *)
  let big =
    let buf = Buffer.create 1_000_000 in
    for i = 0 to 99_999 do
      Buffer.add_string buf (Printf.sprintf "out %d\n" i)
    done;
    Buffer.contents buf
  in
  let path = dir ^ "/out.txt" in
  let oc = open_out_bin path in
  output_string oc big;
  close_out oc;
  let via_string, truncated_string =
    Tool_bash.truncate_output ~full_output_path:path big
  in
  let via_file, truncated_file =
    Tool_bash.truncate_file ~full_output_path:path path
  in
  assert (truncated_string && truncated_file);
  assert (via_string = via_file);
  assert (contains via_file "out 0\n");
  assert (contains via_file "out 99999");
  assert (String.length via_file <= Tool_bash.max_bytes + 512);
  (* Long single line output also truncates head/tail. *)
  let path2 = dir ^ "/out2.txt" in
  let oc = open_out_bin path2 in
  output_string oc (String.make 500_000 'y');
  close_out oc;
  let text2, truncated2 =
    Tool_bash.truncate_file ~full_output_path:path2 path2
  in
  assert truncated2;
  assert (String.length text2 <= Tool_bash.max_bytes + 512);
  (* Foreground execute with large output: truncated preview,
     full output path kept. *)
  (match
     Tool_bash.execute ~authorize:allow_bash ~cwd:dir
       {
         Tool_bash.command = "seq 1 100000";
         workdir = None;
         timeout = None;
         background = None;
       }
   with
   | Ok output ->
       assert output.truncated;
       assert (output.full_output_path <> None);
       assert (contains output.output "full output saved to");
       (match output.full_output_path with
        | Some saved ->
            assert (Sys.file_exists saved);
            Sys.remove saved
        | None -> assert false)
   | Error message -> failwith message);
  print_endline "test_aud2 ok"
