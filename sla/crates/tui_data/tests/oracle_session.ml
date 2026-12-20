type location = { directory : string }
type t = {
  id : string;
  parentID : string option;
  projectID : string;
  title : string option;
  location : location;
  time_created : int64;
  time_updated : int64;
  messages : Message.t list;
}
let history s = s.messages
