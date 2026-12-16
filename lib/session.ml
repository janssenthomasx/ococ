type role = System | User | Assistant

type message = { role : role; content : string }

type t = {
  id : string;
  mutable messages_rev : message list;
}

let role_to_string = function
  | System -> "system"
  | User -> "user"
  | Assistant -> "assistant"

let create id = { id; messages_rev = [] }

let id session = session.id

let add session role content =
  session.messages_rev <- { role; content } :: session.messages_rev

let add_user session content = add session User content

let add_assistant session content = add session Assistant content

let history session = List.rev session.messages_rev

let count session = List.length session.messages_rev

let clear session = session.messages_rev <- []
