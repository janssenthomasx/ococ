type flavor = Posix | Windows
let matches_glob _flavor _rel _pattern = false
let resolve _flavor ~base parts = base ^ "/" ^ String.concat "/" parts
