type t = { snapshot : Snapshot.service option; tool_output : Tool_output.t; shell : string }
let create ~paths:_ ~directory:_ ~project_id:_ ~entries:_ = { snapshot=None; tool_output=Tool_output.make (); shell="" }
let reload _t _entries = ()
