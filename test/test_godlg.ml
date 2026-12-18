open Ocaml_opencode_lib

(* Free limit reached upsell: a 429 FreeUsageLimitError settles
   immediately (QuotaExceeded isRetryable=false in the original
   schema/errors.ts), so provider.free-limit surfaces at once and
   the Go dialog opens instead of after ~84s of retries. *)

let () =
  (* retryable_of: quota never retries on status alone *)
  assert (
    not
      (Provider_transport.retryable_of ~problem:"quota"
         ~status:(Some 429) ~headers:[]
         ~message:"FreeUsageLimitError" ~code:(Some "FreeUsageLimitError")));
  assert (
    Provider_transport.retryable_of ~problem:"rate-limit"
      ~status:(Some 429) ~headers:[] ~message:"slow down" ~code:None);
  assert (
    Provider_transport.retryable_of ~problem:"quota"
      ~status:(Some 429)
      ~headers:[ ("x-should-retry", "true") ]
      ~message:"quota" ~code:None);
  (* FreeLimitGoActiveError never retries, hint or not *)
  assert (
    not
      (Provider_transport.retryable_of ~problem:"quota"
         ~status:(Some 429)
         ~headers:[ ("x-should-retry", "true") ]
         ~message:"FreeLimitGoActiveError" ~code:None));
  assert (
    not
      (Provider_transport.retryable_of ~problem:"invalid-request"
         ~status:(Some 500) ~headers:[] ~message:"bad" ~code:None));
  (* dialog decision + copy *)
  assert (Tui_screens.go_upsell_title = "Free limit reached");
  assert (
    Tui_screens.go_upsell_actions
    = [ "don't show again"; "dismiss"; "subscribe" ]);
  assert (
    Tui_screens.limit_restore_decision
      ~error_type:"provider.free-limit" ~input_empty:true
      ~mode_normal:true ~dialog_open:false ~now_ms:1_000_000.
      { Tui_screens.last_seen_at = None; dont_show = false }
    = Tui_screens.Restore_and_offer);
  assert (
    Tui_screens.limit_restore_decision
      ~error_type:"provider.free-limit" ~input_empty:true
      ~mode_normal:true ~dialog_open:false ~now_ms:1_000_000.
      { Tui_screens.last_seen_at = None; dont_show = true }
    = Tui_screens.Restore_only);
  print_endline "test_godlg ok"
