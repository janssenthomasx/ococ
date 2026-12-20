(* Stub: lib/permission.ml surface tool_namespace_wire uses
   (leaf_request/assert_leaf, publish_target/publish_authorizer,
   pending_tool_content). assert_leaf mirrors the real one: no
   authorizer means Ok (); an installed authorizer decides (and
   may raise, as the real loop settlement does). Every leaf call
   is logged. *)

type leaf_request = {
  action : string;
  resources : string list;
  save : string list option;
  metadata : (string * Message.json) list;
}

type publish_target = {
  provider : string;
  destination : string;
  visibility : string;
  title : string;
}

let leaf_authorizer : (leaf_request -> (unit, string) result) option ref =
  ref None

let publish_authorizer : (publish_target -> (unit, string) result) option ref =
  ref None

let pending_tool_content : Message.tool_content list option ref = ref None


let show_json = function
  | Message.String s -> Printf.sprintf "%S" s
  | Message.Bool b -> string_of_bool b
  | Message.Int i -> string_of_int i
  | Message.Float f -> Printf.sprintf "F%016Lx" (Int64.bits_of_float f)
  | Message.Null -> "null"
  | Message.Array _ -> "[...]"
  | Message.Object _ -> "{...}"

let assert_leaf request =
  Log.add (Printf.sprintf "leaf action=%s resources=[%s] save=%s metadata=[%s]"
          request.action
          (String.concat "," request.resources)
          (match request.save with
           | None -> "-"
           | Some saves -> "[" ^ String.concat "," saves ^ "]")
          (String.concat ","
             (List.map
                (fun (k, v) -> k ^ "=" ^ show_json v)
                request.metadata)));
  match !leaf_authorizer with
  | None -> Ok ()
  | Some authorize -> authorize request
