(* Verbatim extract of lib/provider_plugins.ml lines 86-133
   (trim/strip_trailing_slashes/starts_with/ends_with/gateway_url)
   for the provider_gateway differential oracle. The full module
   is a later slice. *)

let trim = String.trim

let strip_trailing_slashes s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = '/' do
    decr n
  done;
  String.sub s 0 !n

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with ~suffix s =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let contains_ci needle haystack =
  let n = String.lowercase_ascii needle in
  let h = String.lowercase_ascii haystack in
  let ln = String.length n and lh = String.length h in
  let rec go i = i + ln <= lh && (String.sub h i ln = n || go (i + 1)) in
  ln = 0 || go 0

(* gateway.ts gatewayURL: http(s) only, query/hash dropped, trailing
   slashes dropped, and the client suffix removed. *)
let gateway_url input suffix =
  let input = trim input in
  if not (starts_with ~prefix:"http://" input || starts_with ~prefix:"https://" input)
  then None
  else
    let cut =
      let rec find i =
        if i >= String.length input then String.length input
        else if input.[i] = '?' || input.[i] = '#' then i
        else find (i + 1)
      in
      find 0
    in
    let path = strip_trailing_slashes (String.sub input 0 cut) in
    (* A bare origin with no host is not a URL. *)
    let scheme_end = if starts_with ~prefix:"https://" path then 8 else 7 in
    if String.length path <= scheme_end then None
    else if suffix <> "" && ends_with ~suffix path then
      Some (String.sub path 0 (String.length path - String.length suffix))
    else Some path
