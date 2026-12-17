(* Plugin slot-tree resolution, 1:1 semantic port of
   packages/tui/src/plugin/structure.ts (resolveSlots): mounted
   slot paths + plugin claims in enable order in, per-path
   placement buckets plus suppressed/degraded diagnostics out.
   A claim is the extracted text of one JSX render (the host
   process boundary cannot carry the element tree), but every
   placement policy rule is the original's:
   - replace: per target the last-enabled claim wins; an accepted
     boundary swallows every replacement strictly inside it
     (hierarchy beats timeline); a replacement whose target is
     not mounted is suppressed and never degrades.
   - additive claims inside a replaced boundary are suppressed
     (prepend/append on the boundary itself are its contents;
     before/after on it stay outside and survive).
   - an additive claim whose target is not mounted degrades to
     appending on the nearest surviving ancestor, or is
     suppressed when no ancestor is mounted.
   - invalid paths (empty, leading/trailing dot, "..") suppress. *)

type claim = { placement : string; path : string; text : string }

type slotted = {
  before : claim list;
  prepend : claim list;
  append : claim list;
  after : claim list;
  replace : claim option;
}

type suppressed = { claim : claim; by : claim option }
type degraded = { claim : claim; to_path : string }

type resolved = {
  slotted : (string * slotted) list;
  suppressed : suppressed list;
  degraded : degraded list;
}

let empty_slotted =
  { before = []; prepend = []; append = []; after = []; replace = None }

(* structure.ts contains: a path contains every path it prefixes *)
let contains ancestor path =
  let prefix = ancestor ^ "." in
  String.length path > String.length prefix
  && String.sub path 0 (String.length prefix) = prefix

let valid_path path =
  let n = String.length path in
  n > 0 && path.[0] <> '.' && path.[n - 1] <> '.'
  &&
  let rec has_double_dot i =
    i + 1 < n && (path.[i] = '.' && path.[i + 1] = '.' || has_double_dot (i + 1))
  in
  not (has_double_dot 0)

let depth path = List.length (String.split_on_char '.' path)

let surviving_ancestor path paths =
  let rec go index =
    if index <= 0 then None
    else
      let ancestor = String.sub path 0 index in
      if List.mem ancestor paths then Some ancestor
      else
        go
          (match String.rindex_from_opt path (index - 1) '.' with
           | Some i -> i
           | None -> 0)
  in
  go (match String.rindex_opt path '.' with Some i -> i | None -> 0)

let resolve ~paths claims =
  let suppressed = ref [] in
  let degraded = ref [] in
  (* Pass 1: replacement boundaries *)
  let winners : (string * claim) list ref = ref [] in
  List.iter
    (fun claim ->
      if claim.placement = "replace" then
        if (not (valid_path claim.path)) || not (List.mem claim.path paths)
        then suppressed := { claim; by = None } :: !suppressed
        else begin
          (match List.assoc_opt claim.path !winners with
           | Some prior ->
               suppressed := { claim = prior; by = Some claim } :: !suppressed
           | None -> ());
          winners :=
            (claim.path, claim)
            :: List.filter (fun (path, _) -> path <> claim.path) !winners
        end)
    claims;
  let boundaries : (string * claim) list ref = ref [] in
  let containing path =
    List.find_map
      (fun (boundary, winner) ->
        if contains boundary path then Some winner else None)
      !boundaries
  in
  (* shallow boundaries first *)
  !winners
  |> List.sort (fun (a, _) (b, _) -> compare (depth a) (depth b))
  |> List.iter (fun (path, winner) ->
         match containing path with
         | Some outer ->
             suppressed := { claim = winner; by = Some outer } :: !suppressed
         | None -> boundaries := !boundaries @ [ (path, winner) ]);
  (* Pass 2: additive claims in enable order *)
  let buckets : (string * slotted ref) list ref = ref [] in
  let bucket path =
    match List.assoc_opt path !buckets with
    | Some existing -> existing
    | None ->
        let fresh = ref empty_slotted in
        buckets := !buckets @ [ (path, fresh) ];
        fresh
  in
  List.iter
    (fun claim ->
      let kind = claim.placement in
      if kind <> "replace" then
        if not (valid_path claim.path) then
          suppressed := { claim; by = None } :: !suppressed
        else
          let inside =
            if kind = "prepend" || kind = "append" then
              List.assoc_opt claim.path !boundaries
            else None
          in
          let outer =
            match inside with
            | Some _ as value -> value
            | None -> containing claim.path
          in
          match outer with
          | Some winner ->
              suppressed := { claim; by = Some winner } :: !suppressed
          | None ->
              if List.mem claim.path paths then begin
                let cell = bucket claim.path in
                cell :=
                  (match kind with
                   | "before" -> { !cell with before = !cell.before @ [ claim ] }
                   | "prepend" ->
                       { !cell with prepend = !cell.prepend @ [ claim ] }
                   | "after" -> { !cell with after = !cell.after @ [ claim ] }
                   | _ -> { !cell with append = !cell.append @ [ claim ] })
              end
              else
                match surviving_ancestor claim.path paths with
                | None -> suppressed := { claim; by = None } :: !suppressed
                | Some ancestor ->
                    degraded := { claim; to_path = ancestor } :: !degraded;
                    let cell = bucket ancestor in
                    cell := { !cell with append = !cell.append @ [ claim ] })
    claims;
  let slotted =
    List.map (fun (path, cell) -> (path, !cell)) !buckets
  in
  let slotted =
    List.fold_left
      (fun acc (path, winner) ->
        let base =
          Option.value (List.assoc_opt path acc) ~default:empty_slotted
        in
        (path, { base with replace = Some winner })
        :: List.filter (fun (p, _) -> p <> path) acc)
      slotted !boundaries
  in
  {
    slotted;
    suppressed = List.rev !suppressed;
    degraded = List.rev !degraded;
  }

let slotted_for resolved path =
  Option.value (List.assoc_opt path resolved.slotted) ~default:empty_slotted

let lines_of_claims claims =
  List.concat_map (fun claim -> String.split_on_char '\n' claim.text) claims

(* render.tsx Slot composition: before siblings, then replace
   takeover or prepend + host children + append, then after
   siblings. *)
let compose_lines resolved path children =
  let slot = slotted_for resolved path in
  lines_of_claims slot.before
  @ (match slot.replace with
     | Some winner -> lines_of_claims [ winner ]
     | None ->
         lines_of_claims slot.prepend @ children @ lines_of_claims slot.append)
  @ lines_of_claims slot.after

let compose_inline resolved path children =
  compose_lines resolved path children
  |> List.filter (fun line -> line <> "")
  |> String.concat "  "

(* The mounted slot tree (SlotMap paths and where the host mounts
   them): app and the prompt footer trio mount on both routes,
   home.footer(.status) on home, session.composer.top /
   session.panel / sidebar.* in a session (sidebar only while it
   is rendered). *)
let mounted_paths ~home ~sidebar =
  [ "app"; "prompt.footer"; "prompt.footer.status"; "prompt.footer.file" ]
  @ (if home then [ "home.footer"; "home.footer.status" ] else [])
  @ (if home then [] else [ "session.composer.top"; "session.panel" ])
  @ if (not home) && sidebar then [ "sidebar.content"; "sidebar.footer" ]
    else []
