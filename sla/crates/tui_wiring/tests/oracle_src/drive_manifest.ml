type manifest = { ui:string }
let resolve () =
  let script = Twlog.pop_or "drive_manifest" "ws://drive-ui" in
  let result =
    if String.length script >= 6 && String.sub script 0 6 = "error:" then
      Error (String.sub script 6 (String.length script - 6))
    else Ok { ui = script }
  in
  Twlog.logf "drive_manifest.resolve -> %s"
    (match result with Ok m -> Twlog.esc m.ui | Error e -> "error:" ^ Twlog.esc e);
  result
