type settings = { auto : bool; keep : int }

type limit = { context : int; input : int; output : int }

type entry = Message of Message.t

type trigger_reason = Auto_trigger | Overflow_trigger | Manual_trigger

type plan =
  | Skipped
  | Proceed of { budget : int; split : int option; prompt : string; update : bool }

type estimate = { measured : int; estimated : int }

let plan_script : plan list ref = ref []

let estimate_prompt ?system:_ ?tools:_ ~model:_ _entries =
  { measured = 0; estimated = 0 }

let plan ?jobs:_ ~settings:_ ~limit:_ ~model:_ ~reason:_ ~estimate:_ _entries =
  match !plan_script with
  | p :: rest ->
      plan_script := rest;
      p
  | [] -> Skipped
