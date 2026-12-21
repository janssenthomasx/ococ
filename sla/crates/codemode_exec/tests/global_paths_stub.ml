type t = { home : string; data : string; cache : string; config : string; state : string; tmp : string; bin : string; log : string; repos : string; db : string }
let of_env _getenv = { home="/home"; data="/data"; cache="/cache"; config="/config"; state="/state"; tmp="/tmp"; bin="/bin"; log="/log"; repos="/repos"; db="/db" }
let current () = of_env (fun _ -> None)
let join a b = if a = "" then b else if String.length a > 0 && a.[String.length a - 1] = '/' then a ^ b else a ^ "/" ^ b
