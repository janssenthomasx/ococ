(* Structural sharing for large immutable values (the models
   catalog).

   [share v] rebuilds sharing bottom-up: every block whose tag,
   size and (already canonical) fields equal an earlier block's is
   replaced by that earlier block, and equal strings/floats are
   merged. The value's meaning is unchanged; it only becomes a DAG.

   Only for values whose types are deeply immutable (records
   without mutable fields, variants, lists, options, strings,
   floats): sharing a mutable block (ref, array, Hashtbl, Bytes)
   would let one mutation show through every merged copy.
   Closures, lazy and object blocks are left as they are.

   The models.dev catalog decodes to ~12.7 MB of heap of which
   most is repeated: the same capabilities, modality lists, costs,
   variant option JSON and provider headers on thousands of
   models. Shared it is ~2.9 MB (measured on the bundled
   snapshot), for ~0.1 s of hashing, and the decoded-catalog cache
   (Marshal keeps sharing) shrinks with it. *)

module H = Hashtbl.Make (struct
  type t = Obj.t

  let equal a b =
    Obj.tag a = Obj.tag b
    && Obj.size a = Obj.size b
    &&
    if Obj.tag a >= Obj.no_scan_tag then compare a b = 0
    else
      let n = Obj.size a in
      let rec fields i = i >= n || (Obj.field a i == Obj.field b i && fields (i + 1)) in
      fields 0

  (* structural, bounded: never depends on addresses, so a moving
     GC between insert and lookup is harmless *)
  let hash a = Hashtbl.hash_param 20 100 a
end)

(* [sharer ()] is [share] with a table that outlives one call:
   values shared through the same sharer share with each other.
   A catalog decoded provider by provider is shared as each
   provider is decoded, so the unshared ~12.7 MB catalog never
   exists at once (startup peak, --mem 64 and below). *)
let sharer ?(size = 65536) () : Obj.t -> Obj.t =
  let table = H.create size in
  let rec go (o : Obj.t) : Obj.t =
    if not (Obj.is_block o) then o
    else
      let tag = Obj.tag o in
      if
        tag = Obj.closure_tag || tag = Obj.infix_tag || tag = Obj.object_tag
        || tag = Obj.lazy_tag || tag = Obj.forward_tag
        || tag = Obj.abstract_tag || tag = Obj.custom_tag
      then o
      else begin
        (* never write into [o] itself: it may be a structured
           constant in the binary's static data, which the GC does
           not scan, so pointing it at a heap block could dangle
           once the catalog is dropped. A changed block is copied. *)
        let o =
          if tag >= Obj.no_scan_tag then o
          else
            let n = Obj.size o in
            let copy = ref None in
            for i = 0 to n - 1 do
              let f = Obj.field o i in
              let f' = go f in
              if f' != f then begin
                let c =
                  match !copy with
                  | Some c -> c
                  | None ->
                      let c = Obj.dup o in
                      copy := Some c;
                      c
                in
                Obj.set_field c i f'
              end
            done;
            match !copy with Some c -> c | None -> o
        in
        match H.find_opt table o with
        | Some canonical -> canonical
        | None ->
            H.add table o o;
            o
      end
  in
  go

let share (v : 'a) : 'a = Obj.obj (sharer () (Obj.repr v))

let share_with (f : Obj.t -> Obj.t) (v : 'a) : 'a = Obj.obj (f (Obj.repr v))
