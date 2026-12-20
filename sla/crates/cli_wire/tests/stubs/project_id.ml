let script : (string * string) list ref = ref []

let resolve directory =
  Option.value ~default:"global" (List.assoc_opt directory !script)
