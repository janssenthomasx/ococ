(* Session face stub: the closure lib/tui.ml reaches
   (history, count, add_user), from lib/session.ml lines
   229-230 (add_user), 289-297 (history/count). [make] is a
   stub-only constructor seeding the message list in history
   order; the real Session.t carries the full session record
   tui.ml never reads. *)

type t = { mutable messages : Message.t list }

let make messages = { messages }

let history session = session.messages

let count session = List.length session.messages

let add_user ?id ?time_created session text =
  ignore id;
  ignore time_created;
  session.messages <- session.messages @ [ Message.User { text } ]
