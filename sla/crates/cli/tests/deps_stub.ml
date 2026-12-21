type gate_result = { exit_code : int option; message : string }
let run_install _cmd = 0
let gate ~bin:_ ~state_dir:_ ~interactive:_ ~read_line:_ ~write:_ ~run_command:_ ~euid:_ () = { exit_code=None; message="" }
