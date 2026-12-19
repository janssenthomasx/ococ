(* Differential oracle for session_view: prints canonical lines
   for the same case table as session_view_harness.sla.
   Session is stubbed with only the fields session_view.ml
   touches (types from lib/session.ml). *)

module Session = struct
  type t = {
    mutable outcome : string option;
    mutable time_updated : int64;
    mutable time_idle : int64 option;
    mutable time_viewed : int64 option;
  }
end

open Session_view

let opt_i64 = function None -> "-" | Some v -> Int64.to_string v
let opt_str = function None -> "-" | Some s -> s

let canon_attention a =
  Printf.sprintf "(%s,%s,%s,%Ld)" (opt_i64 a.idle) (opt_i64 a.viewed)
    (opt_str a.outcome) a.updated

let canon_session (s : Session.t) =
  Printf.sprintf "(%s,%s,%s,%Ld)" (opt_i64 s.time_idle)
    (opt_i64 s.time_viewed) (opt_str s.outcome) s.time_updated

let att idle viewed outcome updated = { idle; viewed; outcome; updated }

let () =
  let cases =
    [
      att None None None 100L;
      att (Some 50L) None None 100L;
      att (Some 50L) (Some 40L) (Some "succeeded") 100L;
      att (Some 50L) (Some 50L) None 100L;
      att (Some 50L) (Some 60L) (Some "failed") 100L;
      att (Some 0L) (Some 0L) None 0L;
    ]
  in
  List.iteri
    (fun i a ->
      Printf.printf "empty %d %s\n" i (canon_attention (empty ~updated:777L));
      List.iter
        (fun idle ->
          Printf.printf "view %d %Ld %s\n" i idle
            (canon_attention (view a ~idle)))
        [ 0L; 40L; 50L; 51L; 60L ];
      Printf.printf "succ %d %s\n" i
        (canon_attention (execution_succeeded a ~now:200L));
      Printf.printf "fail %d %s\n" i
        (canon_attention (execution_failed a ~now:200L));
      Printf.printf "int-user %d %s\n" i
        (canon_attention
           (execution_interrupted a ~now:200L ~reason:"user"));
      Printf.printf "int-shutdown %d %s\n" i
        (canon_attention
           (execution_interrupted a ~now:200L ~reason:"shutdown"));
      Printf.printf "unread %d %s\n" i (if unread a then "true" else "false"))
    cases;
  (* apply_* over a live session stub *)
  let sessions =
    [
      { Session.outcome = None; time_updated = 100L; time_idle = None; time_viewed = None };
      { Session.outcome = Some "failed"; time_updated = 100L; time_idle = Some 50L; time_viewed = Some 40L };
      { Session.outcome = Some "succeeded"; time_updated = 100L; time_idle = Some 200L; time_viewed = Some 200L };
    ]
  in
  List.iteri
    (fun i s ->
      let copy () =
        { Session.outcome = s.Session.outcome; time_updated = s.Session.time_updated; time_idle = s.Session.time_idle; time_viewed = s.Session.time_viewed }
      in
      let s1 = copy () in
      apply_view s1 ~idle:45L;
      Printf.printf "apply_view %d 45 %s\n" i (canon_session s1);
      let s2 = copy () in
      apply_view s2 ~idle:999L;
      Printf.printf "apply_view %d 999 %s\n" i (canon_session s2);
      List.iter
        (fun (now, outcome, reason) ->
          let s3 = copy () in
          apply_execution s3 ~now ~outcome ~reason;
          Printf.printf "apply_exec %d %Ld %s %s %s\n" i now outcome reason
            (canon_session s3))
        [
          (200L, "succeeded", "");
          (50L, "succeeded", "");
          (49L, "failed", "");
          (200L, "interrupted", "user");
          (200L, "interrupted", "shutdown");
          (50L, "interrupted", "shutdown");
          (200L, "other", "user");
        ])
    sessions
