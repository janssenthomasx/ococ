type notification = {
  id : string;
  type_ : string;
  session_id : string;
  directory : string;
  time : int;
  title : string;
  body : string;
  data : Json.t;
  attention : bool;
}
