(* filesystem/search.ts: two layers over one ignore-aware index.
   - FFF layer (default in a VCS location, OPENCODE_DISABLE_FFF
     unset): the native fff picker indexes the tree respecting
     .gitignore, trims the query, matches loosely (subsequence),
     and an empty query lists everything including the root "/"
     directory entry. Scores sort descending, shorter path first
     on ties (search.ts sort).
   - Ripgrep layer (fff disabled / non-VCS / home): fuzzysort over
     the rg index, empty query lists nothing.
   The index itself comes from rg --files --hidden (ignore files
   honoured, .git internals excluded), falling back to a plain
   walk when rg is absent. Cached per directory for the ripgrep
   layer's 10s refresh interval. *)

type entry = { path : string; kind : string }

let truthy_env name =
  match Sys.getenv_opt name with
  | Some value -> value = "1" || String.lowercase_ascii value = "true"
  | None -> false

let fff_enabled ~directory =
  let gate =
    match Sys.getenv_opt "OPENCODE_DISABLE_FFF" with
    | None -> Sys.os_type <> "Win32"
    | Some _ -> not (truthy_env "OPENCODE_DISABLE_FFF")
  in
  gate
  && Sys.file_exists (Filename.concat directory ".git")
  && directory <> Option.value (Sys.getenv_opt "HOME") ~default:""

let index_cache : (string, float * string list) Hashtbl.t =
  Hashtbl.create 8

let rg_files directory =
  match Tool_glob.find_rg () with
  | None -> None
  | Some _ -> (
      match
        Tool_glob.run_rg ~cwd:directory
          ~args:[ "--no-config"; "--files"; "--hidden"; "--glob"; "!.git" ]
          ~max_items:100_000 ~is_item:(fun _ -> true)
      with
      | Ok outcome when outcome.code = 0 || outcome.lines <> [] ->
          Some outcome.lines
      | _ -> None)

let walk_files directory =
  let files = ref [] in
  let rec walk relative absolute depth =
    if depth <= 32 && List.length !files < 100_000 then
      match (try Some (Sys.readdir absolute) with Sys_error _ -> None) with
      | None -> ()
      | Some names ->
          Array.iter
            (fun name ->
              if name <> ".git" then
                let child_rel =
                  if relative = "" then name else relative ^ "/" ^ name
                in
                let child_abs = absolute ^ "/" ^ name in
                match
                  (try Some (Unix.lstat child_abs)
                   with Unix.Unix_error _ -> None)
                with
                | Some stat when stat.Unix.st_kind = Unix.S_DIR ->
                    walk child_rel child_abs (depth + 1)
                | Some stat when stat.Unix.st_kind = Unix.S_REG ->
                    files := child_rel :: !files
                | _ -> ())
            names
  in
  walk "" directory 0;
  List.rev !files

let index directory =
  let now = Unix.gettimeofday () in
  match Hashtbl.find_opt index_cache directory with
  | Some (at, files) when now -. at < 10. -> files
  | _ ->
      let files =
        match rg_files directory with
        | Some files -> files
        | None -> walk_files directory
      in
      Hashtbl.replace index_cache directory (now, files);
      files

let directories_of files =
  let seen = Hashtbl.create 64 in
  let dirs = ref [] in
  List.iter
    (fun file ->
      let parts = String.split_on_char '/' file in
      let rec prefixes acc = function
        | [] | [ _ ] -> ()
        | part :: rest ->
            let dir = acc ^ part ^ "/" in
            if not (Hashtbl.mem seen dir) then begin
              Hashtbl.add seen dir ();
              dirs := dir :: !dirs
            end;
            prefixes dir rest
      in
      prefixes "" parts)
    files;
  List.rev !dirs

let trim text =
  let n = String.length text in
  let rec first i =
    if i < n && (text.[i] = ' ' || text.[i] = '\t') then first (i + 1)
    else i
  in
  let rec last i =
    if i > 0 && (text.[i - 1] = ' ' || text.[i - 1] = '\t') then last (i - 1)
    else i
  in
  let a = first 0 and b = last n in
  if b <= a then "" else String.sub text a (b - a)

(* fff native score approximation (aiMode picker): optimal
   alignment DP rather than greedy subsequence, so a later
   boundary/consecutive run beats an early scattered match.
   Per matched char: base, consecutive run bonus, segment
   boundary (/, ., -, _, space) and camelCase transition bonus,
   exact-case bonus; gaps and leading offset penalised. Whole
   basename / prefix / substring matches score highest; deeper
   and longer paths decay. *)
let fff_score query path =
  let q = String.lowercase_ascii query in
  let p = String.lowercase_ascii path in
  let qn = String.length q and pn = String.length p in
  let boundary pi =
    pi = 0
    || (let prev = path.[pi - 1] in
        prev = '/' || prev = '.' || prev = '-' || prev = '_' || prev = ' ')
    || (path.[pi - 1] >= 'a' && path.[pi - 1] <= 'z'
       && path.[pi] >= 'A' && path.[pi] <= 'Z')
  in
  (* dp.(qi).(pi): best score matching q[0..qi) within p[0..pi),
     with q[qi-1] matched exactly at p[pi-1] *)
  let neg = -1_000_000 in
  let dp = Array.make_matrix (qn + 1) (pn + 1) neg in
  for pi = 0 to pn do
    dp.(0).(pi) <- 0
  done;
  for qi = 1 to qn do
    for pi = 1 to pn do
      if q.[qi - 1] = p.[pi - 1] then begin
        let bonus =
          10
          + (if boundary (pi - 1) then 18 else 0)
          + (if query.[qi - 1] = path.[pi - 1] then 2 else 0)
        in
        let from_gap =
          if qi = 1 then bonus - min (pi - 1) 20
          else
            let best = ref neg in
            for prev = qi - 1 to pi - 2 do
              if dp.(qi - 1).(prev) > neg / 2 then
                best :=
                  max !best (dp.(qi - 1).(prev) - min (pi - 1 - prev) 12)
            done;
            if !best <= neg / 2 then neg else !best + bonus
        in
        let from_consecutive =
          if qi > 1 && dp.(qi - 1).(pi - 1) > neg / 2 then
            dp.(qi - 1).(pi - 1) + bonus + 14
          else neg
        in
        dp.(qi).(pi) <- max from_gap from_consecutive
      end
    done
  done;
  let best = ref neg in
  for pi = qn to pn do
    if dp.(qn).(pi) > !best then best := dp.(qn).(pi)
  done;
  match if qn = 0 then Some 0 else if !best <= neg / 2 then None else Some !best with
  | None ->
      (* fff native picker matches loosely: a query whose characters
         mostly appear in order still ranks (typo tolerance, e.g.
         "main" surfaces ".gitignore" via i/n). Require at least
         half the query characters matched in order, scored well
         below any full subsequence match. *)
      (* longest common subsequence length *)
      let prev = Array.make (pn + 1) 0 in
      for qi = 0 to qn - 1 do
        let cur = Array.make (pn + 1) 0 in
        for pi = 0 to pn - 1 do
          cur.(pi + 1) <-
            if q.[qi] = p.[pi] then prev.(pi) + 1
            else max prev.(pi + 1) cur.(pi)
        done;
        Array.blit cur 0 prev 0 (pn + 1)
      done;
      let matched = prev.(pn) in
      if qn >= 3 && matched * 2 >= qn then Some (matched * 2 - 50) else None
  | Some score ->
      let basename =
        match String.rindex_opt p '/' with
        | Some slash when slash + 1 < pn ->
            String.sub p (slash + 1) (pn - slash - 1)
        | _ -> p
      in
      let contains hay needle =
        let hn = String.length hay and nn = String.length needle in
        let rec go i =
          i + nn <= hn && (String.sub hay i nn = needle || go (i + 1))
        in
        nn > 0 && go 0
      in
      let stem =
        match String.rindex_opt basename '.' with
        | Some dot when dot > 0 -> String.sub basename 0 dot
        | _ -> basename
      in
      let starts hay =
        String.length hay >= qn && String.sub hay 0 qn = q
      in
      let depth =
        String.fold_left (fun acc c -> if c = '/' then acc + 1 else acc) 0 p
      in
      let score = if basename = q || stem = q then score + 220 else score in
      let score = if starts basename then score + 90 else score in
      let score = if contains basename q then score + 60 else score in
      let score = if contains p q then score + 25 else score in
      Some (score - (depth * 4) - min (pn / 8) 12)

let find ~directory ~query ~kind ~limit =
  let files = index directory in
  let directories = directories_of files in
  let items =
    match kind with
    | Some "file" -> List.map (fun path -> { path; kind = "file" }) files
    | Some "directory" ->
        List.map (fun path -> { path; kind = "directory" }) directories
    | _ ->
        List.map (fun path -> { path; kind = "file" }) files
        @ List.map (fun path -> { path; kind = "directory" }) directories
  in
  let take entries =
    let rec go n = function
      | [] -> []
      | _ when n <= 0 -> []
      | entry :: rest -> entry :: go (n - 1) rest
    in
    go limit entries
  in
  if fff_enabled ~directory then
    let query = trim query in
    if query = "" then
      let root =
        match kind with
        | Some "file" -> []
        | _ -> [ { path = "/"; kind = "directory" } ]
      in
      let sorted =
        List.sort
          (fun a b ->
            let depth entry =
              String.split_on_char '/' entry.path |> List.length
            in
            match compare (depth a) (depth b) with
            | 0 -> (
                match
                  compare (String.length a.path) (String.length b.path)
                with
                | 0 -> String.compare a.path b.path
                | other -> other)
            | other -> other)
          items
      in
      take (root @ sorted)
    else
      items
      |> List.filter_map (fun entry ->
             Option.map (fun score -> (score, entry)) (fff_score query entry.path))
      |> List.sort (fun (score_a, a) (score_b, b) ->
             match compare score_b score_a with
             | 0 -> (
                 match
                   compare (String.length a.path) (String.length b.path)
                 with
                 | 0 -> String.compare a.path b.path
                 | other -> other)
             | other -> other)
      |> List.map snd |> take
  else if query = "" then []
  else
    let paths = List.map (fun entry -> entry.path) items in
    let arr = Array.of_list items in
    Fuzzy.go ~limit
      ~keys:(fun item -> [ Some item ])
      ~score_fn:(fun _scores combined _index -> combined)
      query paths
    |> List.map (fun i -> arr.(i))
