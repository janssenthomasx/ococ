let log : string list ref = ref []
let reset () = log := []
let interrupt id = log := !log @ ["interrupt:" ^ id]; true
let begin_drain id = log := !log @ ["begin:" ^ id]; true
let finish_drain id = log := !log @ ["finish:" ^ id]
