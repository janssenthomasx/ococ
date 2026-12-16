(* codemode/tool.ts inventoryTools + schema/tool.ts idempotent marking:
   which registered tools get wrapped as CodeModeIdempotent when the
   inventory is adapted for a Code Mode run.

   A registration's options carry the Code Mode overrides:
   options.codemode is either [true] (plain Code Mode tool) or an
   object such as [{ idempotent: true }]. Only the object form with
   idempotent exactly [true] wraps, as does an execute already marked
   idempotent at registration (schema/tool.ts [idempotent] wrapper).
   A durable execute is never wrapped idempotent: it keeps its
   start/wait/cancel phases instead. *)

type registration = {
  name : string;
  description : string;
  (* options.codemode as written: Json.Bool true, an object of
     overrides, or absent. *)
  codemode : Json.t option;
  (* execute was wrapped with schema/tool.ts [idempotent]. *)
  execute_idempotent : bool;
  (* execute carries durable phases (schema/tool.ts [durable]). *)
  execute_durable : bool;
}

let registration ?codemode ?(execute_idempotent = false)
    ?(execute_durable = false) ~name ~description () =
  { name; description; codemode; execute_idempotent; execute_durable }

(* codemodeOverrides: the object form only; [true] is not overrides. *)
let codemode_overrides registration =
  match registration.codemode with
  | Some (Json.Object _ as overrides) -> Some overrides
  | _ -> None

(* Whether a registered tool's Code Mode call may run again after a
   suspend. *)
let code_mode_idempotent registration =
  registration.execute_idempotent
  ||
  match codemode_overrides registration with
  | Some overrides -> Json.find "idempotent" overrides = Some (Json.Bool true)
  | None -> false

(* The execute shape adaptTool produces: durable phases win over the
   idempotent wrap. The tag is the one the codemode runtime stamps on
   a wrapped execute ("CodeModeIdempotent"); a plain execute carries
   no tag. *)
type execute_shape = Plain | Idempotent | Durable

let execute_tag = function
  | Idempotent -> Some "CodeModeIdempotent"
  | Plain | Durable -> None

let adapt registration =
  if registration.execute_durable then Durable
  else if code_mode_idempotent registration then Idempotent
  else Plain

(* inventoryTools, reduced to the wrapping decision per tool name; the
   namespace tree rendering lives with the catalog/executor. *)
let inventory_tools registrations =
  List.map (fun registration -> (registration.name, adapt registration)) registrations
