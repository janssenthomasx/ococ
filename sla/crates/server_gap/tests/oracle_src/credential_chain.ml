(* Face: Credential_chain read_file. *)
let read_file path =
  try
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic; Some text
  with _ -> None
