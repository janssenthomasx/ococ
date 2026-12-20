type provider = {
  name : string option;
  identity : string option;
}

type t = {
  providers : (string * provider) list option;
  identities : (string * Json.t) list option;
}
