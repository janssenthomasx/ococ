(* Canonical-output oracle for the shared_cache differential.
   Drives the original on its Virtual_clock; a driver advances
   virtual time in 500ms steps (with real pauses so load threads
   register their sleeps) until each get completes, making
   attempt timestamps deterministic. *)
open Shared_cache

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

let show_exit = function
  | Success v -> "Success " ^ esc v
  | Failure Transport -> "Failure transport"
  | Failure Timeout -> "Failure timeout"
  | Failure (Status c) -> Printf.sprintf "Failure status %d" c
  | Failure Invalid_url -> "Failure invalid_url"
  | Failure (Message m) -> "Failure msg " ^ esc m
  | Failure (Number n) -> Printf.sprintf "Failure number %d" n
  | Die m -> "Die " ^ esc m
  | Interrupt -> "Interrupt"

let vc = Virtual_clock.make ()
let cache = make (Virtual_clock.clock vc)
let calls = ref 0
let outcomes : (string, failure) exit list ref = ref []
let attempt_times : int list ref = ref []

let load () =
  incr calls;
  attempt_times := Virtual_clock.now_ms vc :: !attempt_times;
  match !outcomes with
  | [] -> Interrupt
  | x :: rest ->
      outcomes := rest;
      x

let drive f =
  let done_flag = ref false in
  let result = ref Interrupt in
  let th =
    Thread.create
      (fun () ->
        result := f ();
        done_flag := true)
      ()
  in
  while not !done_flag do
    Virtual_clock.advance vc 500;
    Thread.delay 0.05
  done;
  Thread.join th;
  !result

let get ?interval_ms ?force ?keep ?transient key =
  attempt_times := [];
  let t0 = Virtual_clock.now_ms vc in
  let r = drive (fun () -> get cache ~key ?interval_ms ?force ?keep ?transient ~load ()) in
  let base = match List.rev !attempt_times with [] -> t0 | x :: _ -> x in
  let times =
    List.rev !attempt_times |> List.map (fun t -> t - base)
    |> List.map string_of_int |> String.concat ","
  in
  (r, times)

let () =
  Printf.printf "fp abc %s\n" (fingerprint "abc");
  Printf.printf "fp empty %s\n" (fingerprint "");
  Printf.printf "fp secret-x %s\n" (fingerprint "secret-x");
  let table =
    [ ("transport", Transport); ("timeout", Timeout); ("s408", Status 408);
      ("s429", Status 429); ("s500", Status 500); ("s502", Status 502);
      ("s503", Status 503); ("s504", Status 504); ("s200", Status 200);
      ("s404", Status 404); ("invalid", Invalid_url);
      ("msg", Message "x"); ("num", Number 500) ]
  in
  List.iter
    (fun (name, f) -> Printf.printf "transient %s %b\n" name (transient f))
    table;
  let show tag (r, times) =
    Printf.printf "%s %s calls %d times %s\n" tag (show_exit r) !calls times
  in
  outcomes := [ Success "v1" ];
  show "s1" (get "k1");
  show "s2" (get "k1");
  Virtual_clock.advance vc 600000;
  outcomes := [ Success "v2" ];
  show "s3" (get "k1");
  outcomes := [ Success "v3" ];
  show "s4" (get ~force:true "k1");
  outcomes := [ Failure (Status 503); Failure Transport; Success "v4" ];
  show "s5" (get ~force:true ~transient "k1");
  outcomes :=
    [ Failure (Status 500); Failure (Status 500); Failure (Status 500);
      Failure (Status 500) ];
  show "s6" (get ~force:true ~transient ~keep:(fun _ -> false) "k1");
  outcomes := [ Success "v5" ];
  show "s7" (get ~force:true "k1");
  outcomes := [ Failure (Message "x") ];
  show "s8" (get ~force:true "k1");
  outcomes := [ Failure (Message "x") ];
  show "s9" (get ~force:true ~keep:(fun _ -> false) "k1");
  outcomes := [ Die "boom" ];
  show "s10" (get ~force:true "k1");
  show "s11" (get "k1");
  Virtual_clock.advance vc 600001;
  outcomes := [ Success "v6" ];
  show "s12" (get "k1");
  outcomes := [ Interrupt ];
  show "s13" (get ~force:true "k1");
  show "s14" (get "k1");
  outcomes := [ Success "w1" ];
  show "s15" (get "k2");
  Virtual_clock.advance vc (25 * 3600000);
  outcomes := [ Success "x1" ];
  show "s16" (get "k3");
  outcomes := [ Failure (Message "gone") ];
  show "s17" (get ~force:true "k2");
  outcomes := [ Success "y1" ];
  show "s18" (get ~interval_ms:172800000 "k4");
  Virtual_clock.advance vc (3 * 86400000);
  outcomes := [ Failure (Message "kept") ];
  show "s19" (get ~interval_ms:172800000 ~force:true "k4");
  let h = get_async cache ~key:"k4" ~interval_ms:172800000 ~load () in
  Printf.printf "s20 poll %s calls %d\n"
    (match poll h with Some e -> show_exit e | None -> "none")
    !calls
