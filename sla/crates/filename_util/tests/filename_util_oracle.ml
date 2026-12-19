(* Oracle for filename_util: OCaml stdlib Filename/String. *)
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let cat_case d f =
  Printf.printf "concat(%s,%s)=%s\n" (esc d) (esc f) (esc (Filename.concat d f))

let dir_case p = Printf.printf "dirname(%s)=%s\n" (esc p) (esc (Filename.dirname p))

let split_case s =
  Printf.printf "split(%s)=[%s]\n" (esc s)
    (String.concat ";" (List.map esc (String.split_on_char ':' s)))

let () =
  cat_case "a" "b";
  cat_case "a/" "b";
  cat_case "" "b";
  cat_case "a" "/b";
  cat_case "/" "b";
  cat_case "a" "";
  cat_case "." "b";
  cat_case "a//" "b";
  cat_case "" "";
  cat_case "a/b" "c/d";
  dir_case "a/b";
  dir_case "a";
  dir_case "/a";
  dir_case "a/";
  dir_case "/";
  dir_case "";
  dir_case "a/b/c";
  dir_case "a//b";
  dir_case "//a";
  dir_case "a/b/";
  dir_case ".";
  dir_case "..";
  dir_case "../x";
  split_case "";
  split_case "a";
  split_case "a:";
  split_case ":a";
  split_case "::";
  split_case "a:b:c";
  split_case "a::b";
  split_case ":"
