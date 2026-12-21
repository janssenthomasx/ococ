type t = { home : string; data : string; cache : string; config : string; state : string; tmp : string; bin : string; log : string; repos : string; db : string }
let of_env _getenv = { home="/home"; data="/data"; cache="/cache"; config="/config"; state="/state"; tmp="/tmp"; bin="/bin"; log="/log"; repos="/repos"; db="/db" }
