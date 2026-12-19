(* Stutter report R1/R2/R3 regression.
   R2: discovery_overlay must keep exact serialized-equality
   semantics (changed/added only, NaN-cost snapshots compare by
   their JSON form) while not serializing unchanged snapshots.
   R3: message render cache must retain entries per width, so
   returning to a previously seen width does not re-render the
   whole history. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_stutter: " ^ name)

let snap id models : Models_catalog.snapshot =
  {
    provider = Models_catalog.empty_provider id;
    models;
    environment = [];
  }

let ids snaps =
  List.map (fun (s : Models_catalog.snapshot) -> s.provider.id) snaps

let () =
  (* R2 semantics *)
  let a = snap "a" [ Models_catalog.empty_model "a" "m1" ] in
  let b = snap "b" [] in
  let base = [ a; b ] in
  check "physical identity is unchanged"
    (Models_catalog.discovery_overlay ~base base = []);
  let a_copy = snap "a" [ Models_catalog.empty_model "a" "m1" ] in
  check "structural copy is unchanged"
    (ids (Models_catalog.discovery_overlay ~base [ a_copy; b ]) = []);
  let b_changed = snap "b" [ Models_catalog.empty_model "b" "m2" ] in
  let added = snap "ollama" [] in
  check "changed and added kept"
    (ids (Models_catalog.discovery_overlay ~base [ a; b_changed; added ])
     = [ "b"; "ollama" ]);
  (* NaN cost: structural <> says different, JSON form decides.
     Whatever snapshot_to_json emits for NaN, two snapshots with
     the same NaN cost must compare unchanged, exactly as the
     old serialize-both-sides comparison did. *)
  let nan_model =
    {
      (Models_catalog.empty_model "n" "m") with
      cost =
        [
          {
            Models_catalog.tier_size = None;
            input = Float.nan;
            output = 1.0;
            cache_read = 0.0;
            cache_write = 0.0;
          };
        ];
    }
  in
  let nan_base = [ snap "n" [ nan_model ] ] in
  let nan_copy = [ snap "n" [ { nan_model with id = "m" } ] ] in
  check "NaN cost compares by JSON form"
    (Models_catalog.discovery_overlay ~base:nan_base nan_copy = []);
  (* R2 cost: overlay over a large unchanged catalog must not
     allocate serialization-sized garbage. 200 providers x 50
     models, result physically shared with base (the poll path). *)
  let big =
    List.init 200 (fun p ->
        snap
          (Printf.sprintf "provider-%d" p)
          (List.init 50 (fun m ->
               Models_catalog.empty_model
                 (Printf.sprintf "provider-%d" p)
                 (Printf.sprintf "model-%d" m))))
  in
  let a0 = Gc.allocated_bytes () in
  let overlay = Models_catalog.discovery_overlay ~base:big big in
  let alloc_mb = (Gc.allocated_bytes () -. a0) /. 1048576.0 in
  Printf.printf "discovery_overlay unchanged alloc=%.2fMB\n%!" alloc_mb;
  check "unchanged overlay empty" (overlay = []);
  check "unchanged overlay does not serialize" (alloc_mb < 1.0);
  (* R3: width A -> B -> A must hit the cache on return. *)
  let model = { Message.id = "only"; providerID = "custom"; variant = None } in
  let messages =
    List.init 400 (fun i ->
        Message.assistant ~id:(Printf.sprintf "msg-%d" i) ~agent:"build"
          ~model ~finish:"stop" ~time_completed:1100L
          [
            Message.Text
              {
                text =
                  Printf.sprintf
                    "Answer %d with **bold** and enough plain words to \
                     wrap across several lines at either width here."
                    i;
                native = None;
              };
          ])
  in
  let render width =
    Tui_message.render_messages_window ~width ~height:40 ~offset:None
      messages
  in
  ignore (render 120);
  ignore (render 80);
  let a0 = Gc.allocated_bytes () in
  ignore (render 120);
  let alloc_mb = (Gc.allocated_bytes () -. a0) /. 1048576.0 in
  Printf.printf "resize return-to-width alloc=%.2fMB\n%!" alloc_mb;
  check "return to seen width hits cache" (alloc_mb < 1.0);
  print_endline "test_stutter ok"
