#!/usr/bin/env python3
"""Phase 2 (hark sla-size): last-use copy -> move in the SLA frontend (sla_lower.ml).
Applied once to the frontend worktree; each edit asserts its anchor matches exactly once."""
import sys
p = sys.argv[1]
s = open(p).read()

def sub(old, new, count=1):
    global s
    n = s.count(old)
    if n != count:
        raise SystemExit(f"anchor count {n} != {count}: {old[:120]!r}")
    s = s.replace(old, new)

# ---- globals ------------------------------------------------------------
sub('''let copy_outline_min =
  match Sys.getenv_opt "SLA_COPY_OUTLINE_MIN" with
  | Some v -> (try int_of_string (String.trim v) with _ -> 64)
  | None -> 64
''', '''let copy_outline_min =
  match Sys.getenv_opt "SLA_COPY_OUTLINE_MIN" with
  | Some v -> (try int_of_string (String.trim v) with _ -> 64)
  | None -> 64

(* hark sla-size phase 2: last-use copy -> move.  A deep copy
   whose source is provably dead right after the copy is
   replaced by a byte move (the destination takes over the
   source's Vec buffers; no fresh buffers, no deep fixup):
   - the source is a fresh temporary home: a literal, call or
     value-branch result allocated while lowering this very
     expression (never named, never borrowed, never released);
   - the source is the returned / block-tail binding itself,
     owned by this frame (let-bound home, by-value parameter
     entry copy, match payload copy) and exempt from the
     exit release;
   - Vec growth: the old buffer dies, so its elements move
     into the new buffer instead of being deep-copied and the
     duplicates released.
   SLA_MOVE=0 disables every rewrite (output byte-identical to
   the pre-phase-2 frontend).  SLA_MOVE_STATS=1 prints per-kind
   site counts to stderr. *)
let move_on =
  match Sys.getenv_opt "SLA_MOVE" with
  | Some "0" -> false
  | _ -> true
let move_stats_on = Sys.getenv_opt "SLA_MOVE_STATS" <> None
let move_stats : (string, int) Hashtbl.t = Hashtbl.create 8
let move_count kind =
  Hashtbl.replace move_stats kind
    (1 + (try Hashtbl.find move_stats kind with Not_found -> 0))
let () =
  at_exit (fun () ->
      if move_stats_on then
        Hashtbl.iter
          (fun k v -> Printf.eprintf "sla-move: %s %d\\n" k v)
          move_stats)
(* moves of at least this many bytes call the shared
   [__sla_move_<n>] helper (SLA_MOVE_OUTLINE_BYTES, default 48:
   six word copies already outweigh the call sequence) *)
let move_outline_bytes =
  match Sys.getenv_opt "SLA_MOVE_OUTLINE_BYTES" with
  | Some v -> (try int_of_string (String.trim v) with _ -> 48)
  | None -> 48
(* home register -> allocation sequence number (aggregate
   and Vec homes); the counter orders allocations so a home
   allocated while lowering an expression is recognisable *)
let fresh_home_seq : (string, int) Hashtbl.t = Hashtbl.create 4096
let fresh_home_ctr = ref 0
let note_fresh_home home =
  incr fresh_home_ctr;
  Hashtbl.replace fresh_home_seq home !fresh_home_ctr
(* homes owned by a binding of the current function *)
let owned_homes : (string, unit) Hashtbl.t = Hashtbl.create 256
(* byte-move helpers shared by size: size -> unit, in order *)
let move_helpers : (int, unit) Hashtbl.t = Hashtbl.create 16
let move_helper_order : int list ref = ref []
''')

# ---- allocation tracking --------------------------------------------------
sub('''and aggregate_alloc ctx size =
  let home = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc %d" home (max 1 size));
  home
''', '''and aggregate_alloc ctx size =
  let home = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc %d" home (max 1 size));
  note_fresh_home home;
  home

(* hark sla-size phase 2: syntactic forms whose value is a
   fresh owned home (the same set [let] binds directly). *)
and fresh_value_kind (e : expr) =
  match e.edesc with
  | Struct_lit _ | Enum_lit _ | Call _ | Method_call _ | Assoc_call _
  | If_expr _ | Match_expr _ -> true
  | _ -> false

(* [aggregate_home] plus whether the home is a fresh
   temporary: a fresh-value form whose home register was
   allocated while lowering [e] itself. *)
and aggregate_home_mv ctx env (e : expr) : string * ty * bool =
  let c0 = !fresh_home_ctr in
  let (src, ty) = aggregate_home ctx env e in
  let fresh =
    move_on && fresh_value_kind e
    && (match Hashtbl.find_opt fresh_home_seq src with
        | Some n -> n > c0
        | None -> false)
  in
  (src, ty, fresh)

and lower_vec_value_mv ctx env ?expected (e : expr) : string * ty * bool =
  let c0 = !fresh_home_ctr in
  let (src, elem) = lower_vec_value ctx env ?expected e in
  let fresh =
    move_on
    && (fresh_value_kind e
        || (match e.edesc with Assoc_call ("Vec", "new", _) -> true | _ -> false))
    && (match Hashtbl.find_opt fresh_home_seq src with
        | Some n -> n > c0
        | None -> false)
  in
  (src, elem, fresh)

(* The returned / block-tail binding owned by this frame:
   [Some reg] when [e] is a plain binding whose home this
   function allocated for it and nothing was moved out of it. *)
and owned_local_home ctx env (e : expr) =
  if not move_on then None
  else
    match e.edesc with
    | Ident name -> (
        match List.assoc_opt name env with
        | Some (reg, (Struct_ty _ | Enum_ty _ | Vec_ty _), _)
          when Hashtbl.mem owned_homes reg
               && not (Hashtbl.mem ctx.ref_params name)
               && not (Hashtbl.mem ctx.ref_slots reg)
               && not (place_or_field_moved ctx name) ->
            Some reg
        | _ -> None)
    | _ -> None

(* Byte move of an aggregate/Vec home: the destination takes
   the source's buffers.  Large moves call a helper shared by
   size ([__sla_move_<n>]). *)
and move_home ctx kind dst src size =
  move_count kind;
  if dst <> src then
    with_mark ctx "MOVE" kind (fun () ->
        if copy_outline_min > 0 && size >= move_outline_bytes
        then begin
          if not (Hashtbl.mem move_helpers size) then begin
            Hashtbl.add move_helpers size ();
            move_helper_order := !move_helper_order @ [ size ]
          end;
          emit ctx (Printf.sprintf "call @__sla_move_%d(%s, %s)" size dst src)
        end else copy_bytes ctx dst src size)

and move_aggregate ctx span kind dst src ty =
  move_home ctx kind dst src (aggregate_size ctx span ty)

and copy_or_move_aggregate ctx span kind dst src ty fresh =
  if fresh then move_aggregate ctx span kind dst src ty
  else copy_aggregate ctx span dst src ty

and copy_or_move_vec ctx span kind dst src elem fresh =
  if fresh then move_home ctx kind dst src 32
  else vec_copy_into ctx span dst src elem
''')

sub('''and vec_home_alloc ctx =
  let home = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc 32" home);
''', '''and vec_home_alloc ctx =
  let home = fresh_reg ctx in
  emit ctx (Printf.sprintf "%s = stack_alloc 32" home);
  note_fresh_home home;
''')

# ---- M1: struct/enum literal field fill (store_value_at) -------------------
sub('''  | Struct_ty _ | Enum_ty _ ->
      let (src, sty) = aggregate_home ctx env value in
      if sty <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name sty) (ty_name fty));
      copy_aggregate ctx span (addr_of ctx home off) src fty
  | Vec_ty elem ->
      let (src, selem) = lower_vec_value ctx env ~expected:elem value in
      if Vec_ty selem <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name (Vec_ty selem)) (ty_name fty));
      vec_copy_into ctx span (addr_of ctx home off) src elem
''', '''  | Struct_ty _ | Enum_ty _ ->
      let (src, sty, fresh) = aggregate_home_mv ctx env value in
      if sty <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name sty) (ty_name fty));
      copy_or_move_aggregate ctx span "fill" (addr_of ctx home off) src fty fresh
  | Vec_ty elem ->
      let (src, selem, fresh) = lower_vec_value_mv ctx env ~expected:elem value in
      if Vec_ty selem <> fty then
        err span
          (Printf.sprintf "value has type %s, expected %s"
             (ty_name (Vec_ty selem)) (ty_name fty));
      copy_or_move_vec ctx span "fill_vec" (addr_of ctx home off) src elem fresh
''')

# ---- M2: block tail into the branch result home --------------------------
sub('''  | Some t, `Agg (home, aty) ->
      let (src, sty) = aggregate_home ctx env' t in
      if sty <> aty then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s" (ty_name sty)
             (ty_name aty));
      copy_aggregate ctx t.espan home src aty
  | Some t, `Vec (home, elem) ->
      let (src, selem) = lower_vec_value ctx env' ~expected:elem t in
      if Vec_ty selem <> Vec_ty elem then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s"
             (ty_name (Vec_ty selem)) (ty_name (Vec_ty elem)));
      vec_copy_into ctx t.espan home src elem
''', '''  | Some t, `Agg (home, aty) ->
      let local = block_local_owned ctx env env' t in
      let (src, sty, fresh) = aggregate_home_mv ctx env' t in
      if sty <> aty then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s" (ty_name sty)
             (ty_name aty));
      copy_or_move_aggregate ctx t.espan
        (if local then "tail_local" else "tail") home src aty
        (fresh || local)
  | Some t, `Vec (home, elem) ->
      let local = block_local_owned ctx env env' t in
      let (src, selem, fresh) = lower_vec_value_mv ctx env' ~expected:elem t in
      if Vec_ty selem <> Vec_ty elem then
        err t.espan
          (Printf.sprintf
             "branch tail has type %s, expected %s"
             (ty_name (Vec_ty selem)) (ty_name (Vec_ty elem)));
      copy_or_move_vec ctx t.espan
        (if local then "tail_local_vec" else "tail_vec") home src elem
        (fresh || local)
''')
sub('''and lower_block_into ctx env (b : block) result =
''', '''(* hark sla-size phase 2: a block tail naming an owned binding
   declared in this very block: the block-exit release exempts
   it (its value leaves as the result), so the tail copy is the
   binding's last use. *)
and block_local_owned ctx env env' (t : expr) =
  match t.edesc with
  | Ident name -> (
      match owned_local_home ctx env' t with
      | Some reg -> (
          match List.assoc_opt name env with
          | Some (outer_reg, _, _) -> outer_reg <> reg
          | None -> true)
      | None -> false)
  | _ -> false

and lower_block_into ctx env (b : block) result =
''')

# ---- M3: return / function tail ------------------------------------------
sub('''           let (src, sty) = aggregate_home ctx env e in
           if sty <> ret then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name sty) (ty_name ret));
           copy_aggregate ctx s.sspan out src ret;
           release_for_return ctx env (Some e);
           emit_terminator ctx "return"
''', '''           let local = owned_local_home ctx env e <> None in
           let (src, sty, fresh) = aggregate_home_mv ctx env e in
           if sty <> ret then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name sty) (ty_name ret));
           copy_or_move_aggregate ctx s.sspan
             (if local then "ret_local" else "ret") out src ret
             (fresh || local);
           release_for_return ctx env (Some e);
           emit_terminator ctx "return"
''')
sub('''           let (src, selem) = lower_vec_value ctx env ~expected:elem e in
           if Vec_ty selem <> Vec_ty elem then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name (Vec_ty selem)) (ty_name (Vec_ty elem)));
           vec_copy_into ctx s.sspan out src elem;
           release_for_return ctx env (Some e);
           emit_terminator ctx "return"
''', '''           let local = owned_local_home ctx env e <> None in
           let (src, selem, fresh) = lower_vec_value_mv ctx env ~expected:elem e in
           if Vec_ty selem <> Vec_ty elem then
             err s.sspan
               (Printf.sprintf
                  "return value has type %s, expected %s"
                  (ty_name (Vec_ty selem)) (ty_name (Vec_ty elem)));
           copy_or_move_vec ctx s.sspan
             (if local then "ret_local_vec" else "ret_vec") out src elem
             (fresh || local);
           release_for_return ctx env (Some e);
           emit_terminator ctx "return"
''')
sub('''          let (src, sty) = aggregate_home ctx env' t in
          if sty <> ret then
            err t.espan
              (Printf.sprintf
                 "function tail has type %s, expected %s"
                 (ty_name sty) (ty_name ret));
          copy_aggregate ctx t.espan out src ret;
          release_for_return ctx env' (Some t);
          emit_terminator ctx "return"
''', '''          let local = owned_local_home ctx env' t <> None in
          let (src, sty, fresh) = aggregate_home_mv ctx env' t in
          if sty <> ret then
            err t.espan
              (Printf.sprintf
                 "function tail has type %s, expected %s"
                 (ty_name sty) (ty_name ret));
          copy_or_move_aggregate ctx t.espan
            (if local then "ret_local" else "ret") out src ret
            (fresh || local);
          release_for_return ctx env' (Some t);
          emit_terminator ctx "return"
''')

# ---- M4: push argument ----------------------------------------------------
sub('''    | Struct_ty _ | Enum_ty _ ->
        let (src, sty) = aggregate_home ctx env arg in
        if sty <> elem then
          err arg.espan
            (Printf.sprintf
               "push argument has type %s, expected %s"
               (ty_name sty) (ty_name elem));
        let tmp =
          aggregate_alloc ctx (aggregate_size ctx arg.espan elem)
        in
        copy_aggregate ctx arg.espan tmp src elem;
        fun addr -> copy_aggregate ctx arg.espan addr tmp elem
    | Vec_ty inner ->
        let (src, selem) = lower_vec_value ctx env ~expected:inner arg in
        if Vec_ty selem <> elem then
          err arg.espan
            (Printf.sprintf
               "push argument has type %s, expected %s"
               (ty_name (Vec_ty selem)) (ty_name elem));
        let tmp = vec_home_alloc ctx in
        vec_copy_into ctx arg.espan tmp src inner;
        fun addr -> vec_copy_into ctx arg.espan addr tmp inner
''', '''    | Struct_ty _ | Enum_ty _ ->
        let (src, sty, fresh) = aggregate_home_mv ctx env arg in
        if sty <> elem then
          err arg.espan
            (Printf.sprintf
               "push argument has type %s, expected %s"
               (ty_name sty) (ty_name elem));
        (* hark sla-size phase 2: the staging copy [tmp] (it
           guards against [src] aliasing the pushed Vec's own
           buffer across a grow) is dead after the store, so the
           store moves it; a fresh temporary [src] is its own
           staging home. *)
        if fresh then begin
          move_count "push_src";
          (fun addr -> move_aggregate ctx arg.espan "push" addr src elem)
        end else begin
          let tmp =
            aggregate_alloc ctx (aggregate_size ctx arg.espan elem)
          in
          copy_aggregate ctx arg.espan tmp src elem;
          if move_on then
            (fun addr -> move_aggregate ctx arg.espan "push" addr tmp elem)
          else (fun addr -> copy_aggregate ctx arg.espan addr tmp elem)
        end
    | Vec_ty inner ->
        let (src, selem, fresh) = lower_vec_value_mv ctx env ~expected:inner arg in
        if Vec_ty selem <> elem then
          err arg.espan
            (Printf.sprintf
               "push argument has type %s, expected %s"
               (ty_name (Vec_ty selem)) (ty_name elem));
        if fresh then begin
          move_count "push_src_vec";
          (fun addr -> move_home ctx "push_vec" addr src 32)
        end else begin
          let tmp = vec_home_alloc ctx in
          vec_copy_into ctx arg.espan tmp src inner;
          if move_on then (fun addr -> move_home ctx "push_vec" addr tmp 32)
          else (fun addr -> vec_copy_into ctx arg.espan addr tmp inner)
        end
''')

# ---- M6: whole-aggregate assignment from a fresh value --------------------
sub('''                     let (src, sty) = aggregate_home ctx env value in
                     if sty <> ty then
                       err s.sspan
                         (Printf.sprintf
                            "assignment to '%s' has type %s, \\
                             expected %s"
                            name (ty_name sty) (ty_name ty));
                     if src <> old_reg then
                       release_overwritten ctx name old_reg ty;
                     copy_aggregate ctx s.sspan old_reg src ty;
''', '''                     let (src, sty, fresh) = aggregate_home_mv ctx env value in
                     if sty <> ty then
                       err s.sspan
                         (Printf.sprintf
                            "assignment to '%s' has type %s, \\
                             expected %s"
                            name (ty_name sty) (ty_name ty));
                     if src <> old_reg then
                       release_overwritten ctx name old_reg ty;
                     copy_or_move_aggregate ctx s.sspan "assign" old_reg src ty fresh;
''')

# ---- M8: Vec growth moves the elements -----------------------------------
sub('''  let grow_into root idx =
    emit ctx (Printf.sprintf "%s = alloc %s" root bytes);
    vec_copy_loop ctx e.espan root oldbuf len elem;
''', '''  let grow_move =
    move_on
    && (match elem with
        | Struct_ty _ | Enum_ty _ | Vec_ty _ -> stride mod 8 = 0
        | _ -> false)
  in
  let grow_into root idx =
    emit ctx (Printf.sprintf "%s = alloc %s" root bytes);
    if grow_move then begin
      (* hark sla-size phase 2: the old buffer dies with the
         grow, so its elements move (word copy of len*stride
         bytes) instead of a deep copy plus duplicate release. *)
      move_count "grow";
      let nbytes = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = mul %s, %d" nbytes len stride);
      let wi = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = 0 as u64" wi);
      let l_c = fresh_label ctx "VGROW_MV_COND" in
      let l_b = fresh_label ctx "VGROW_MV_BODY" in
      let l_e = fresh_label ctx "VGROW_MV_END" in
      emit_label ctx l_c;
      let more = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ult %s, %s" more wi nbytes);
      emit_terminator ctx (Printf.sprintf "br %s -> %s, %s" more l_b l_e);
      emit_label ctx l_b;
      let sp = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" sp oldbuf wi);
      Hashtbl.replace ctx.addr_canon sp (vec_canon ctx oldbuf ^ "+dyn");
      let dp = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = ptr_add %s, %s" dp root wi);
      Hashtbl.replace ctx.addr_canon dp (vec_canon ctx root ^ "+dyn");
      let w = fresh_reg ctx in
      emit ctx (Printf.sprintf "%s = load %s+0 as u64" w sp);
      emit ctx (Printf.sprintf "store %s+0, %s as u64" dp w);
      emit ctx (Printf.sprintf "^%s" sp);
      emit ctx (Printf.sprintf "^%s" dp);
      emit ctx (Printf.sprintf "%s = add %s, 8" wi wi);
      emit_terminator ctx (Printf.sprintf "jmp %s" l_c);
      emit_label ctx l_e
    end else
    vec_copy_loop ctx e.espan root oldbuf len elem;
''')
sub('''    if has_dup_releasable_interior ctx elem then begin
      let gi = fresh_reg ctx in''', '''    if (not grow_move) && has_dup_releasable_interior ctx elem then begin
      let gi = fresh_reg ctx in''')

# ---- owned-home registration ----------------------------------------------
sub('''            | Struct_lit _ | Enum_lit _ | Call _ | Method_call _
            | Assoc_call _ | If_expr _ | Match_expr _ ->
                (* Fresh home from the literal / call / branch
                   expression: bind it directly. *)
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   aggregate copied in. *)
                let home =
                  aggregate_alloc ctx (aggregate_size ctx s.sspan ty)
                in
                copy_aggregate ctx s.sspan home (operand_text opnd) ty;
                ((name, (home, ty, true)) :: env, false))''', '''            | Struct_lit _ | Enum_lit _ | Call _ | Method_call _
            | Assoc_call _ | If_expr _ | Match_expr _ ->
                (* Fresh home from the literal / call / branch
                   expression: bind it directly. *)
                Hashtbl.replace owned_homes (operand_text opnd) ();
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   aggregate copied in. *)
                let home =
                  aggregate_alloc ctx (aggregate_size ctx s.sspan ty)
                in
                copy_aggregate ctx s.sspan home (operand_text opnd) ty;
                Hashtbl.replace owned_homes home ();
                ((name, (home, ty, true)) :: env, false))''')
sub('''            | Assoc_call _ | Call _ | Method_call _ | If_expr _
            | Match_expr _ ->
                (* Fresh home from Vec::new() / call / branch
                   expression: bind it directly. *)
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   Vec deep-copied in. *)
                let home = vec_home_alloc ctx in
                vec_copy_into ctx s.sspan home (operand_text opnd) elem;
                ((name, (home, ty, true)) :: env, false))''', '''            | Assoc_call _ | Call _ | Method_call _ | If_expr _
            | Match_expr _ ->
                (* Fresh home from Vec::new() / call / branch
                   expression: bind it directly. *)
                Hashtbl.replace owned_homes (operand_text opnd) ();
                ((name, (operand_text opnd, ty, true)) :: env, false)
            | _ ->
                (* Copy semantics: a fresh home with the source
                   Vec deep-copied in. *)
                let home = vec_home_alloc ctx in
                vec_copy_into ctx s.sspan home (operand_text opnd) elem;
                Hashtbl.replace owned_homes home ();
                ((name, (home, ty, true)) :: env, false))''')
sub('''                 copy_aggregate ctx f.fspan home p.pname p.pty;
                 (p.pname, (home, p.pty, true))''', '''                 copy_aggregate ctx f.fspan home p.pname p.pty;
                 Hashtbl.replace owned_homes home ();
                 (p.pname, (home, p.pty, true))''')
sub('''                 vec_copy_into ctx f.fspan home p.pname elem;
                 (p.pname, (home, p.pty, true))''', '''                 vec_copy_into ctx f.fspan home p.pname elem;
                 Hashtbl.replace owned_homes home ();
                 (p.pname, (home, p.pty, true))''')
sub('''  | Struct_ty _ | Enum_ty _ ->
      let dst = aggregate_alloc ctx (aggregate_size ctx span fty) in
      copy_aggregate ctx span dst (addr_of ctx home off) fty;
      (bname, (dst, fty, true)) :: env
  | Vec_ty elem ->
      let dst = vec_home_alloc ctx in
      vec_copy_into ctx span dst (addr_of ctx home off) elem;
      (bname, (dst, fty, true)) :: env''', '''  | Struct_ty _ | Enum_ty _ ->
      let dst = aggregate_alloc ctx (aggregate_size ctx span fty) in
      copy_aggregate ctx span dst (addr_of ctx home off) fty;
      Hashtbl.replace owned_homes dst ();
      (bname, (dst, fty, true)) :: env
  | Vec_ty elem ->
      let dst = vec_home_alloc ctx in
      vec_copy_into ctx span dst (addr_of ctx home off) elem;
      Hashtbl.replace owned_homes dst ();
      (bname, (dst, fty, true)) :: env''')
# per-function reset (both function and test entry points)
sub('''  Hashtbl.clear ctx.ref_params;
  Hashtbl.clear ctx.fn_params;
  List.iter
    (fun (p : param) -> Hashtbl.replace ctx.fn_params p.pname ())
    f.params;''', '''  Hashtbl.clear ctx.ref_params;
  Hashtbl.clear ctx.fn_params;
  Hashtbl.clear owned_homes;
  List.iter
    (fun (p : param) -> Hashtbl.replace ctx.fn_params p.pname ())
    f.params;''')
sub('''  ctx.loop_frames <- [];
  Hashtbl.clear ctx.borrow_params;
  Hashtbl.clear ctx.ref_params;
  Hashtbl.clear ctx.fn_params;''', '''  ctx.loop_frames <- [];
  Hashtbl.clear ctx.borrow_params;
  Hashtbl.clear ctx.ref_params;
  Hashtbl.clear ctx.fn_params;
  Hashtbl.clear owned_homes;''')

# ---- move helper emission ---------------------------------------------------
sub('''  helpers_fix 0 0;
''', '''  helpers_fix 0 0;
  (* hark sla-size phase 2: shared byte-move helpers, one per
     moved size (registration never recurses). *)
  List.iter
    (fun size ->
       Buffer.add_string ctx.out
         (Printf.sprintf "@__sla_move_%d(sla_mv_dst: ptr, sla_mv_src: ptr) -> void:\\n" size);
       emit_label ctx "L_ENTRY";
       copy_bytes ctx "sla_mv_dst" "sla_mv_src" size;
       emit_terminator ctx "return";
       Buffer.add_char ctx.out '\\n')
    !move_helper_order;
''')
open(p, 'w').write(s)
print("phase2 patch applied")
