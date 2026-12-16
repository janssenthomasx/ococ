(* Session aligned with opencode packages/schema/src/session.ts
   (Session.Info subset) and session-message.ts (Session.Message.Info).
   Full Info also carries projectID, location, cost, tokens, outcome,
   permissions, revert and fork; those join with their segments. *)

type t = {
  id : string;
  parentID : string option;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable title : string option;
  time_created : int64;
  mutable time_updated : int64;
  mutable messages_rev : Message.t list;
}

(* core/src/agent.ts: defaultID = "build" *)
let default_agent = "build"

let create ?parentID ?agent ?model ?title id =
  let now = Message.now_ms () in
  {
    id;
    parentID;
    agent;
    model;
    title;
    time_created = now;
    time_updated = now;
    messages_rev = [];
  }

let create_new ?parentID ?agent ?model ?title () =
  create ?parentID ?agent ?model ?title (Message.create_session_id ())

let id session = session.id

let touch session = session.time_updated <- Message.now_ms ()

let add_message session message =
  session.messages_rev <- message :: session.messages_rev;
  touch session;
  message

let add_user session text = ignore (add_message session (Message.user text))

let add_system session text =
  ignore (add_message session (Message.system text))

(* Assistant messages require agent and model in the original schema.
   Agent falls back to the original default "build". Model comes from
   the session or the argument; until the provider/model segment wires
   a real selected model, an unset model is an empty ref sentinel. *)
let add_assistant ?agent ?model session text =
  let agent =
    match agent with
    | Some agent -> agent
    | None -> Option.value session.agent ~default:default_agent
  in
  let model =
    match model with
    | Some model -> model
    | None ->
        Option.value session.model
          ~default:{ Message.id = ""; providerID = ""; variant = None }
  in
  ignore (add_message session (Message.assistant_text ~agent ~model text))

let history session = List.rev session.messages_rev

let count session = List.length session.messages_rev

let clear session =
  session.messages_rev <- [];
  touch session
