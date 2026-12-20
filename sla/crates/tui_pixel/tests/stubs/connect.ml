(* Differential stub for lib/connect.ml: verbatim attempt type,
   placeholders, copy title and link_rows that lib/tui_pixel.ml
   consumes. *)

let rename_title = "Rename account"
let rename_placeholder = "Account name"

(* keybind.ts dialog.integration.* *)

let copy_key = "tab"

type attempt = {
  attempt_id : string;
  url : string;
  instructions : string;
  notice : string option;
  mode : [ `Auto | `Code ];
  paste : bool;
  expires_ms : int;
}


let key_placeholder = "API key"


let oauth_code instructions =
  let len = String.length instructions in
  let is_code_char c =
    (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
  in
  let rec scan i =
    if i + 9 > len then None
    else if
      is_code_char instructions.[i]
      && is_code_char instructions.[i + 1]
      && is_code_char instructions.[i + 2]
      && is_code_char instructions.[i + 3]
      && instructions.[i + 4] = '-'
      && is_code_char instructions.[i + 5]
      && is_code_char instructions.[i + 6]
      && is_code_char instructions.[i + 7]
      && is_code_char instructions.[i + 8]
    then
      let tail =
        if i + 9 < len && is_code_char instructions.[i + 9] then 10 else 9
      in
      Some (String.sub instructions i tail)
    else scan (i + 1)
  in
  scan 0


let copy_value attempt =
  Option.value (oauth_code attempt.instructions) ~default:attempt.url

let copy_action_title attempt =
  if oauth_code attempt.instructions <> None then "copy code"
  else "copy link"


let code_placeholder = "Authorization code"
let paste_placeholder = "Redirect URL"

let paste_waiting_text =
  "Waiting for authorization\xe2\x80\xa6 Press enter to open the link. If \
   the browser can't reach this machine, paste the URL it was redirected \
   to."


(* LinkRows: at most two rows, broken where a URL would wrap, the
   second truncated. Width is dialog medium minus insets. *)
let link_rows ~terminal_width url =
  let width =
    min (Tui_dialog.dialog_width Tui_dialog.Medium) (terminal_width - 2)
    - (Tui_dialog.dialog_inset * 2)
  in
  let width = max 1 width in
  if String.length url <= width then [ url ]
  else
    let head = String.sub url 0 width in
    let last_index char =
      let rec find i =
        if i < 0 then -1 else if head.[i] = char then i else find (i - 1)
      in
      find (width - 1)
    in
    let cut =
      max (last_index '/') (max (last_index '?') (last_index '&'))
    in
    let at = if cut > 0 && cut < width then cut + 1 else width in
    [
      String.sub url 0 at;
      Tui.truncate width (String.sub url at (String.length url - at));
    ]


let skip_title = "Skip"
let type_your_own_title = "Type your own answer"
