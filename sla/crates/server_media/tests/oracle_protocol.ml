(* Oracle stub for Protocol: route record and the
   error_status table, copied verbatim from lib/protocol.ml. *)

type route = {
  group : string;
  method_ : string;
  operation : string;
  path : string;
  experimental : bool;
}

let errors =
  [
    ("LocationNotFoundError", 404);
    ("InvalidRequestError", 400);
    ("RpcError", 400);
    ("RpcInternalError", 500);
    ("UnauthorizedError", 401);
    ("ConflictError", 409);
    ("SessionBusyError", 409);
    ("ServiceUnavailableError", 503);
    ("UnknownError", 500);
    ("ProviderNotFoundError", 404);
    ("IntegrationNotFoundError", 404);
    ("IntegrationAttemptNotFoundError", 404);
    ("IntegrationMethodNotFoundError", 404);
    ("ProjectNotFoundError", 404);
    ("FileNotFoundError", 404);
    ("PluginNotFoundError", 404);
    ("AgentNotFoundError", 404);
    ("SessionNotFoundError", 404);
    ("MessageNotFoundError", 404);
    ("SkillNotFoundError", 404);
    ("SkillLoadError", 502);
    ("McpServerNotFoundError", 404);
    ("CommandNotFoundError", 404);
    ("CommandExecutionError", 500);
    ("InvalidCursorError", 400);
    ("PermissionNotFoundError", 404);
    ("PermissionSavedNotFoundError", 404);
    ("FormNotFoundError", 404);
    ("FormAlreadySettledError", 409);
    ("FormInvalidAnswerError", 400);
    ("ForbiddenError", 403);
    ("PtyNotFoundError", 404);
    ("PtyFeatureUnsupportedError", 501);
    ("ShellNotFoundError", 404);
    ("ModelNotFoundError", 404);
    ("UnsupportedModelError", 422);
    ("ProviderRequestError", 502);
    ("AutomationNotFoundError", 404);
    ("VideoNotFoundError", 404);
    ("BlobNotFoundError", 404);
    ("ArtifactNotFoundError", 404);
    ("MachineNotFoundError", 404);
    ("PushDeviceNotFoundError", 404);
    ("WorktreeError", 400);
    (* groups/vcs.ts *)
    ("VcsInitNotSupportedError", 501);
  ]

let error_status name = List.assoc_opt name errors
