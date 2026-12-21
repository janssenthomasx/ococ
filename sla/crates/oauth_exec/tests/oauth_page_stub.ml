let success ?provider:_ () = "<html>success</html>"
let error ?provider:_ detail = "<html>error: " ^ detail ^ "</html>"
let cancelled ?provider:_ () = "<html>cancelled</html>"
let bootstrap ~token_path:_ ~provider:_ () = "<html>bootstrap</html>"
