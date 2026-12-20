(* Protocol stub: route/match_route scripted; the durable
   table copied from lib/protocol.ml (session_event_types
   minus the ephemeral family, plus worktree.resolved). *)
type route = { group : string; method_ : string; operation : string;
               path : string; experimental : bool }

let session_event_types = [
    "session.created";
    "session.agent.selected";
    "session.model.selected";
    "session.moved";
    "session.renamed";
    "session.metadata.updated";
    "session.permissions";
    "session.viewed";
    "session.archived";
    "session.unarchived";
    "session.message.content.updated";
    "session.usage.recorded";
    "session.usage.updated";
    "session.deleted";
    "session.forked";
    "session.inbox.delivered";
    "session.inbox.enqueued";
    "session.inbox.cancelled";
    "session.inbox.delivery.changed";
    "session.execution.started";
    "session.execution.succeeded";
    "session.execution.failed";
    "session.execution.interrupted";
    "session.instructions.updated";
    "session.synthetic";
    "session.skill.activated";
    "session.shell.started";
    "session.shell.ended";
    "session.step.started";
    "session.step.first-token";
    "session.step.streamed";
    "session.step.ended";
    "session.step.failed";
    "session.text.started";
    "session.text.delta";
    "session.text.ended";
    "session.reasoning.started";
    "session.reasoning.delta";
    "session.reasoning.ended";
    "session.tool.input.started";
    "session.tool.input.delta";
    "session.tool.input.ended";
    "session.tool.called";
    "session.tool.durable";
    "session.tool.progress";
    "session.tool.success";
    "session.tool.failed";
    "session.retry.scheduled";
    "session.compaction.started";
    "session.compaction.delta";
    "session.compaction.ended";
    "session.compaction.failed";
    "session.revert.staged";
    "session.revert.cleared";
    "session.revert.committed";
  ]

let durable_event_types =
  List.filter
    (fun type_ ->
      not
        (List.mem type_
           [ "session.usage.updated"; "session.text.delta";
             "session.reasoning.delta"; "session.tool.input.delta";
             "session.tool.progress"; "session.compaction.delta" ]))
    session_event_types
  @ [ "worktree.resolved" ]

let is_durable_event_type type_ = List.mem type_ durable_event_types

let durable_version type_ =
  if List.mem type_
       [ "session.deleted"; "session.forked";
         "session.instructions.updated"; "session.tool.success";
         "session.tool.failed" ]
  then 2 else 1

let match_queue : (route * (string * string) list) option list ref = ref []
let script_match values = match_queue := !match_queue @ values

let match_route ~method_ ~path =
  Host_log.add (Printf.sprintf "protocol.match %s %s" method_ path);
  match !match_queue with
  | value :: rest -> match_queue := rest; value
  | [] -> None

let other_event_types = [
    "server.connected";
    "session.status";
    "session.idle";
    "permission.asked";
    "permission.replied";
    "form.created";
    "form.replied";
    "form.cancelled";
    "model.updated";
    "provider.updated";
    "agent.updated";
    "config.updated";
    "project.updated";
    "command.updated";
    "skill.updated";
    "plugin.updated";
    "filesystem.changed";
    "pty.created";
    "pty.updated";
    "pty.exited";
    "pty.deleted";
    "persistent-pty.added";
    "persistent-pty.removed";
    "persistent-pty.updated";
    "shell.created";
    "shell.exited";
    "shell.deleted";
    "credential.updated";
    "credential.switched";
    "integration.updated";
    "reference.updated";
    "websearch.updated";
    "models-dev.refreshed";
    "location.shutdown";
    "tui.command.execute";
    "tui.prompt.append";
    "tui.session.select";
    "tui.toast.show";
    "installation.update-available";
    "installation.updated";
    "vcs.branch.updated";
    "mcp.status.changed";
    "mcp.resources.changed";
    "experimental.mcp.event";
    "experimental.job.updated";
    "experimental.push.updated";
    "artifact.updated";
    "env_secret.updated";
    "experimental.space.updated";
    "experimental.space.deleted";
    "experimental.space.resync";
    "session.asset.added";
    "session.asset.updated";
    "session.asset.removed";
    "worktree.updated";
    "worktree.resolved";
    "session.usage.updated";
    "session.text.delta";
    "session.reasoning.delta";
    "session.tool.input.delta";
    "session.tool.progress";
    "session.compaction.delta";
    "worktree.resolved";
  ]

let event_types = session_event_types @ other_event_types

let is_event_type type_ =
  List.mem type_ event_types
  || (String.length type_ > 4 && String.sub type_ 0 4 = "rpc.")
