#!/usr/bin/env python3
"""Phase 2b (hark sla-size): outline release (drop) glue into shared per-type helpers
without turning real frees into no-ops.  Applied after p2_patch.py."""
import sys
p = sys.argv[1]
s = open(p).read()

def sub(old, new, count=1):
    global s
    n = s.count(old)
    if n != count:
        raise SystemExit(f"anchor count {n} != {count}: {old[:120]!r}")
    s = s.replace(old, new)

sub('''(* byte-move helpers shared by size: size -> unit, in order *)''', '''(* hark sla-size phase 2b: release-glue outlining.  The ASM
   route frees a block only through F4 provenance
   (ocaml-sci lib/release_prov.ml): an alloc root, or a load
   from a slot of a fresh Alloc home that never escapes, where
   escaping includes deriving a pointer from the home
   ([ptr_add]).  So
   - a struct release with any releasable field at offset > 0
     derives a pointer from the struct's address inline, which
     already disqualifies every slot of that home: none of the
     releases it emits can be a real free, and a call to the
     shared [__sla_release_<T>] helper (which also escapes the
     address) frees exactly as much;
   - a Vec's per-element interior loop releases through
     [ptr_add] slots of the buffer, which are never homes, so
     it frees nothing either and moves into
     [__sla_relelems_<elem>(buf, len)]; the buffer's own root
     release (a fresh load of home+0) stays inline, so a
     qualifying Vec home still frees its buffer.
   Struct releases whose releasable fields all sit at offset 0
   stay inline.  SLA_REL_OUTLINE=0 disables (byte-identical to
   phase 2 output). *)
let rel_outline_on =
  match Sys.getenv_opt "SLA_REL_OUTLINE" with
  | Some "0" -> false
  | _ -> true
let relelems_helpers : (string, ty) Hashtbl.t = Hashtbl.create 16
let relelems_helper_order : string list ref = ref []
(* byte-move helpers shared by size: size -> unit, in order *)''')

# struct branch
sub('''      end else begin
        ctx.release_expanding <- name :: ctx.release_expanding;
        let sl = struct_layout ctx Sla_error.dummy_span name in
        List.iter
          (fun (_, fty, off) ->
             release_at ctx (addr_of ctx addr off) fty)
          sl.sl_fields;
        ctx.release_expanding <-
          (match ctx.release_expanding with
           | _ :: rest -> rest
           | [] -> [])
      end''', '''      end else begin
        let sl = struct_layout ctx Sla_error.dummy_span name in
        let expand () =
          ctx.release_expanding <- name :: ctx.release_expanding;
          List.iter
            (fun (_, fty, off) ->
               release_at ctx (addr_of ctx addr off) fty)
            sl.sl_fields;
          ctx.release_expanding <-
            (match ctx.release_expanding with
             | _ :: rest -> rest
             | [] -> [])
        in
        let derives =
          List.exists
            (fun (_, fty, off) -> off > 0 && has_releasable_interior ctx fty)
            sl.sl_fields
        in
        if rel_outline_on && copy_outline_min > 0 && derives then
          outline_or_inline ctx
            ~register:(fun () ->
                if not (Hashtbl.mem ctx.release_helpers name) then begin
                  Hashtbl.add ctx.release_helpers name ty;
                  ctx.release_helper_order <-
                    ctx.release_helper_order @ [ name ]
                end)
            ~call:(Printf.sprintf "call @%s(%s)"
                     (release_helper_name "__sla_release_" name) addr)
            expand
        else expand ()
      end''')

# vec branch: interior loop
sub('''      if has_releasable_interior ctx elem then begin
        let stride = vec_elem_stride ctx Sla_error.dummy_span elem in
        let len = vec_load_len ctx addr in
        let i = fresh_reg ctx in''', '''      if has_releasable_interior ctx elem then begin
        let len = vec_load_len ctx addr in
        if rel_outline_on && copy_outline_min > 0 then begin
          let hname = relelems_helper_name elem in
          outline_or_inline ctx
            ~register:(fun () ->
                if not (Hashtbl.mem relelems_helpers hname) then begin
                  Hashtbl.add relelems_helpers hname elem;
                  relelems_helper_order := !relelems_helper_order @ [ hname ]
                end)
            ~call:(Printf.sprintf "call @%s(%s, %s)" hname buf len)
            (fun () -> release_elems_loop ctx buf len elem)
        end else
          release_elems_loop ctx buf len elem
      end;
      (* Route A: free the current buffer generation's
         alloc root; releasing the loaded [buf] alone is a
         machine no-op (F4 provenance). *)
      vec_release_current_root ctx addr buf ~except:None
  | _ -> ()

(* hark sla-size phase 2b: the per-element interior release
   loop of a Vec value ([buf], [len] already loaded). *)
and release_elems_loop ctx buf len elem =
      begin
        let stride = vec_elem_stride ctx Sla_error.dummy_span elem in
        let i = fresh_reg ctx in''')
sub('''        release_at ctx slot elem;
        emit ctx (Printf.sprintf "^%s" slot);
        emit ctx (Printf.sprintf "%s = add %s, 1" i i);
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
        emit_label ctx l_end
      end;
      (* Route A: free the current buffer generation's
         alloc root; releasing the loaded [buf] alone is a
         machine no-op (F4 provenance). *)
      vec_release_current_root ctx addr buf ~except:None
  | _ -> ()
''', '''        release_at ctx slot elem;
        emit ctx (Printf.sprintf "^%s" slot);
        emit ctx (Printf.sprintf "%s = add %s, 1" i i);
        emit_terminator ctx (Printf.sprintf "jmp %s" l_cond);
        emit_label ctx l_end
      end

and relelems_helper_name elem =
  let tn = ty_name elem in
  let b = Buffer.create (String.length tn + 24) in
  Buffer.add_string b "__sla_relelems_";
  String.iter
    (fun c ->
       match c with
       | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> Buffer.add_char b c
       | _ -> Buffer.add_char b '_')
    tn;
  Buffer.add_char b '_';
  Buffer.add_string b (String.sub (Digest.to_hex (Digest.string tn)) 0 8);
  Buffer.contents b
''')

# emission: release helpers and relelems helpers until fixpoint
sub('''  emit_release_helpers 0;
''', '''  let rec emit_relelems_helpers idx =
    if idx < List.length !relelems_helper_order then begin
      let hname = List.nth !relelems_helper_order idx in
      let elem = Hashtbl.find relelems_helpers hname in
      Buffer.add_string ctx.out
        (Printf.sprintf "@%s(sla_rel_buf: ptr, sla_rel_len: u64) -> void:\\n"
           hname);
      emit_label ctx "L_ENTRY";
      ctx.release_expanding <- [];
      release_elems_loop ctx "sla_rel_buf" "sla_rel_len" elem;
      if not ctx.diverged then emit_terminator ctx "return";
      Buffer.add_char ctx.out '\\n';
      emit_relelems_helpers (idx + 1)
    end
  in
  let rec rel_fix nr ne =
    emit_release_helpers nr;
    let nr' = List.length ctx.release_helper_order in
    emit_relelems_helpers ne;
    let ne' = List.length !relelems_helper_order in
    if List.length ctx.release_helper_order > nr' then rel_fix nr' ne'
  in
  rel_fix 0 0;
''')
open(p, 'w').write(s)
print("phase2b patch applied")
