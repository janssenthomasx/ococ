(* Scripted Random.int queue (multipart boundaries). *)
let queue : int list ref = ref []
let int bound =
  match !queue with
  | value :: rest ->
      queue := rest;
      value mod bound
  | [] -> 0
let float _bound = 0.0
