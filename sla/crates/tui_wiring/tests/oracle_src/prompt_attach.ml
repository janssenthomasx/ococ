type content = { text:string }
let clipboard_result : content option ref = ref None
let read_clipboard () =
  Twlog.logf "prompt_attach.read_clipboard -> %s"
    (match !clipboard_result with
     | Some c -> Twlog.esc c.text | None -> "-");
  !clipboard_result
