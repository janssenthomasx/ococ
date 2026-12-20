(* Oracle for the skill_builtins differential: drives the
   real lib/skill_builtins.ml (verbatim copy in oracle_src/)
   and prints the canonical lines mirrored case-for-case by
   tests/skill_builtins_harness.sla.

   Canonical form for a string s: len <= 200 -> "T:" + esc(s);
   else "L:<len>:H:<fnv1a64 hex>:F:<esc first 40 bytes>
   :E:<esc last 40 bytes>:S:<esc '#' header lines,
   ';'-joined>". esc maps bytes < 32, > 126, and backslash
   to \xNN. *)

let hex_digit n = if n < 10 then Char.chr (48 + n) else Char.chr (87 + n)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b < 32 || b > 126 || b = 92 then begin
        Buffer.add_char buf '\\';
        Buffer.add_char buf 'x';
        Buffer.add_char buf (hex_digit (b / 16));
        Buffer.add_char buf (hex_digit (b mod 16))
      end
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let fnv s =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c))) 1099511628211L)
    s;
  Printf.sprintf "%016Lx" !h

let headers s =
  let lines = String.split_on_char '\n' s in
  let hs =
    List.filter (fun l -> String.length l > 0 && l.[0] = '#') lines
  in
  String.concat ";" (List.map esc hs)

let canon s =
  let n = String.length s in
  if n <= 200 then "T:" ^ esc s
  else
    Printf.sprintf "L:%d:H:%s:F:%s:E:%s:S:%s" n (fnv s)
      (esc (String.sub s 0 40))
      (esc (String.sub s (n - 40) 40))
      (headers s)

let line tag value = Printf.printf "%s=%s\n" tag (canon value)
let bline tag b = Printf.printf "%s=%s\n" tag (if b then "true" else "false")
let iline tag v = Printf.printf "%s=%d\n" tag v

let oline tag = function
  | None -> Printf.printf "%s=none\n" tag
  | Some v -> Printf.printf "%s=some:%s\n" tag (canon v)

let files = Skill_builtins.opencode_api_files

let () =
  line "md:opencode_md" Skill_builtins.opencode_md;
  line "md:opencode_api_md" Skill_builtins.opencode_api_md;
  line "md:report_md" Skill_builtins.report_md;
  line "md:codemode_agents_md" Skill_builtins.codemode_agents_md;
  line "md:browser_md" Skill_builtins.browser_md;
  line "desc:opencode" Skill_builtins.opencode_description;
  line "desc:report" Skill_builtins.report_description;
  line "desc:codemode_agents" Skill_builtins.codemode_agents_description;
  line "desc:browser" Skill_builtins.browser_description;
  iline "count" (List.length files);
  List.iteri
    (fun i (path, content) ->
      line (Printf.sprintf "f%dp" i) path;
      line (Printf.sprintf "f%dc" i) content)
    files;
  line "paths" (String.concat ";" (List.map fst files));
  iline "total"
    (List.fold_left
       (fun acc (path, content) -> acc + String.length path + String.length content)
       0 files);
  List.iteri
    (fun i (path, _) ->
      oline (Printf.sprintf "lk%d" i) (List.assoc_opt path files))
    files;
  let misses =
    [
      "";
      "api.md ";
      "API.md";
      "api/agent";
      "api//agent.md";
      "/api/agent.md";
      "api/agent.md/";
      "api/session.md";
      "opencode/api.md";
      "api/session/index";
      "api/worktree.mdx";
      " api.md";
      "api\\agent.md";
      "api.md\n";
      "api/session/message.md ";
      "api/session/messag.md";
      "api/session/message.mdd";
      "API/AGENT.MD";
      "api.md\000";
    ]
  in
  List.iteri
    (fun i m -> oline (Printf.sprintf "lk-miss%d" i) (List.assoc_opt m files))
    misses;
  iline "uniq"
    (List.fold_left
       (fun acc (path, content) ->
         match List.assoc_opt path files with
         | Some c when c = content -> acc + 1
         | _ -> acc)
       0 files);
  (* List.nth_opt raises Invalid_argument on negative
     indices; the port's projection returns None there, so
     the oracle guards negatives to None. *)
  let path_at i =
    if i < 0 then None
    else match List.nth_opt files i with Some (p, _) -> Some p | None -> None
  in
  let content_at i =
    if i < 0 then None
    else match List.nth_opt files i with Some (_, c) -> Some c | None -> None
  in
  oline "at-1p" (path_at (-1));
  oline "at-1c" (content_at (-1));
  oline "at0p" (path_at 0);
  oline "at0c" (content_at 0);
  oline "at33p" (path_at 33);
  oline "at33c" (content_at 33);
  oline "at34p" (path_at 34);
  oline "at34c" (content_at 34);
  oline "at100p" (path_at 100);
  oline "at100c" (content_at 100);
  oline "at-100p" (path_at (-100));
  List.iteri
    (fun i (path, content) ->
      bline (Printf.sprintf "eq%d" i) (path_at i = Some path && content_at i = Some content))
    files
