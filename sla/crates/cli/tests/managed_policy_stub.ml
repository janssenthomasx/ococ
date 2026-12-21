let statements_of_json _policies = []
let statements_of_entries _entries = []
let denied _statements _action _target = false
let integration_denied _statements _credentials _id = false
let plugin_denied _statements ~target:_ ~spec:_ = false
type statement = { id : string }
