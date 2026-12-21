type request = {
  settings : Json.t;
  headers : (string * string) list;
  body : Json.t;
}

type info = { id : string; request : request }
