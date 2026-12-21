type info = { id : string; status : string; file : string; pid : int option; exit : int option; signal : string option; killed : string option; completed : int option; started : int; command : string; cwd : string; shell : string }
type t = { mutable next : int }
type spec = { command : string; cwd : string option; timeout_ms : int option; metadata : Json.t }
let create ?shell:_ ?env:_ registry (_spec : spec) = registry.next <- registry.next + 1; Ok { id="shell-" ^ string_of_int registry.next; status="completed"; file=""; pid=None; exit=Some 0; signal=None; killed=None; completed=Some 0; started=0; command=""; cwd=""; shell="/bin/bash" }
let get _registry _id = None
let output _registry _id ~cursor:_ ~limit:_ = None
let stop _registry _id _reason = ()
let release _registry _id = ()

let info_json info = Json.Object [("id", Json.String info.id); ("status", Json.String info.status)]
let directory_name = "shell"
let make ~output_dir:_ ~directory:_ () = { next = 0 }
