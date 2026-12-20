type request = { session_id:string; id:string }
let pending : request list ref = ref []
let pending_requests () =
  Twlog.logf "permission.pending_requests n=%d" (List.length !pending);
  !pending
