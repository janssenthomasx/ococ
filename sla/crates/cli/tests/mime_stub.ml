let detect_media_type bytes =
  if String.length bytes >= 4 && String.sub bytes 0 4 = "\137PNG" then Some "image/png"
  else if String.length bytes >= 3 && String.sub bytes 0 3 = "\255\216\255" then Some "image/jpeg"
  else if String.length bytes >= 4 && String.sub bytes 0 4 = "%PDF" then Some "application/pdf"
  else None
let file_media_type bytes _path = detect_media_type bytes
let media_type_extension = function "image/png" -> Some "png" | "image/jpeg" -> Some "jpg" | "application/pdf" -> Some "pdf" | _ -> None
let base64_decode _data = ""
let detect_media bytes = detect_media_type bytes
