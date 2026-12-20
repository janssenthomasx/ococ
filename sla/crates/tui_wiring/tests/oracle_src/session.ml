type location = { directory:string; workspaceID:string option }
type t = { id:string; mutable title:string option; location:location;
           projectID:string; subpath:string option;
           parentID:string option; time_created:int64;
           time_updated:int64; time_archived:int64 option;
           mutable history:Message.t list }
let id s = s.id
let history s = s.history
let create ~location id =
  Twlog.logf "session.create id=%s dir=%s ws=%s" (Twlog.esc id)
    (Twlog.esc location.directory) (Twlog.opt_s location.workspaceID);
  { id; title=None; location; projectID="proj-created"; subpath=None;
    parentID=None; time_created=0L; time_updated=0L; time_archived=None;
    history=[] }
let touch s = Twlog.logf "session.touch id=%s" (Twlog.esc s.id)
let make ~id ~title ~directory ?workspaceID ~projectID ?subpath ?parentID
    ~created ~updated ?archived ?(history=[]) () =
  { id; title; location={directory; workspaceID}; projectID; subpath;
    parentID; time_created=created; time_updated=updated;
    time_archived=archived; history }
