(* Differential oracle for shell_cleanup. argv[1] = data dir
   (built identically for both sides by the runner). Prints
   is_output_file table, terminated ids, and remaining files. *)

open Shell_cleanup

let () =
  let names =
    [
      "sh_0123456789ab.out"; "sh_0123456789abc.out"; "sh_0123456789abX.out";
      "sh_0123456789ab"; "sh_0123456789a.out"; "sh_0123456789AB.out";
      "sh_0123456789ag.out"; "sh_.out"; "sh_0123456789ab.out.bak";
      "xsh_0123456789ab.out"; "sh_0123456789ab.OUt"; "sh_ffffffffffff.out";
      "sh_0123456789ab..out"; "sh_0123456789abx.out"; ""; "sh_";
      "sh_0123456789ab.out "; " sh_0123456789ab.out";
    ]
  in
  List.iteri
    (fun i n ->
      Printf.printf "isout %d %s\n" i (if is_output_file n then "true" else "false"))
    names;
  let data_dir = Sys.argv.(1) in
  let now = 1_700_000_000.0 in
  let day = 86_400.0 in
  let shell = Filename.concat data_dir "shell" in
  let p1 = Filename.concat shell "proj1" in
  let p2 = Filename.concat shell "proj2" in
  let mk path age_days =
    let oc = open_out path in
    output_string oc "x";
    close_out oc;
    let t = now -. (age_days *. day) in
    Unix.utimes path t t
  in
  mk (Filename.concat p1 "sh_aaaaaaaaaaaa.out") 10.0;
  mk (Filename.concat p1 "sh_bbbbbbbbbbbb.out") 1.0;
  mk (Filename.concat p1 "sh_cccccccccccc.out") 10.0;
  mk (Filename.concat p1 "notes.txt") 30.0;
  mk (Filename.concat p1 "sh_dddddddddddd.out") 7.0;
  mk (Filename.concat p2 "sh_eeeeeeeeeeee.out") 8.0;
  mk (Filename.concat p2 "sh_ffffffffffff.out") 6.0;
  mk (Filename.concat shell "sh_999999999999.out") 30.0;
  let procs =
    [
      { id = "run1"; output_path = Filename.concat p1 "sh_cccccccccccc.out"; running = true; started_at = now -. (10.0 *. day); exited_at = None };
      { id = "done-old"; output_path = Filename.concat p1 "sh_aaaaaaaaaaaa.out"; running = false; started_at = now -. (20.0 *. day); exited_at = Some (now -. (10.0 *. day)) };
      { id = "done-fresh"; output_path = Filename.concat p1 "sh_bbbbbbbbbbbb.out"; running = false; started_at = now -. (2.0 *. day); exited_at = Some (now -. (1.0 *. day)) };
      { id = "done-gone"; output_path = Filename.concat p1 "sh_111111111111.out"; running = false; started_at = now -. (1.0 *. day); exited_at = Some (now -. (0.5 *. day)) };
      { id = "done-nostamp-old"; output_path = Filename.concat p2 "sh_eeeeeeeeeeee.out"; running = false; started_at = now -. (9.0 *. day); exited_at = None };
      { id = "done-edge"; output_path = Filename.concat p1 "sh_dddddddddddd.out"; running = false; started_at = now -. (8.0 *. day); exited_at = Some (now -. (7.0 *. day)) };
    ]
  in
  let terminated = ref [] in
  cleanup ~data_dir ~now ~processes:procs
    ~terminate:(fun id -> terminated := id :: !terminated) ();
  Printf.printf "terminated [%s]\n" (String.concat ";" (List.rev !terminated));
  let list dir =
    Sys.readdir dir |> Array.to_list |> List.sort String.compare
  in
  Printf.printf "remain-shell [%s]\n" (String.concat ";" (list shell));
  Printf.printf "remain-p1 [%s]\n" (String.concat ";" (list p1));
  Printf.printf "remain-p2 [%s]\n" (String.concat ";" (list p2))
