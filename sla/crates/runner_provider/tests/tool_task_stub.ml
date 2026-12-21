module Subagent = struct
  let field_descriptions = [ ("description","Subagent task description"); ("prompt","Subagent prompt"); ("subagent_type","Subagent type") ]
  let description ?(wait=false) ?(join=false) () = "Subagent wait=" ^ string_of_bool wait ^ " join=" ^ string_of_bool join
end
