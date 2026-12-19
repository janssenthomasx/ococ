(* Server/protocol contract, 1:1 semantic replica of opencode.
   Route group, method, operation name and path are transcribed from
   packages/protocol/src/groups/*.ts (HttpApiGroup.make /
   HttpApiEndpoint.<method>("<operation>", "<path>")) at source HEAD
   8db90e87. Event type names are from packages/schema/src/session-event.ts
   and the other schema event definitions listed in docs/PROTOCOL.md.
   Do not invent routes, operation names or event types here. *)

type route = {
  group : string;
  method_ : string;
  operation : string;
  path : string;
  experimental : bool;
}

let route group method_ operation path =
  let experimental =
    let prefix = "/api/experimental/" in
    path = "/api/experimental"
    || (String.length path >= String.length prefix
        && String.sub path 0 (String.length prefix) = prefix)
  in
  (* OpenAPI identifiers of experimental routes carry the
     "experimental." prefix (groups/*.ts annotate identifier);
     stable routes never do. *)
  let operation =
    if
      experimental
      && not
           (String.length operation >= 13
            && String.sub operation 0 13 = "experimental.")
    then "experimental." ^ operation
    else operation
  in
  { group; method_; operation; path; experimental }

(* String pattern constraints carried by protocol schemas into the
   OpenAPI document (schema model/config/agent/instruction/prompt). *)
let string_patterns =
  [
    "^[^/#]+\\/[^#]+(?:#[^#]+)?$";
    "^[^/#]+$";
    "^[^#]+$";
    "^#[0-9a-fA-F]{6}$";
    "^[a-z0-9][a-z0-9._-]*$";
    "^[a-z][a-z0-9._-]*$";
    "^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}==|[A-Za-z0-9+/]{3}=)?$";
  ]

let routes =
  [
    route "server.agent" "GET" "agent.list" "/api/agent";
    route "server.agent" "GET" "agent.get" "/api/agent/:agentID";
    route "server.experimental" "GET" "artifacts.providers" "/api/experimental/artifacts/providers";
    route "server.experimental" "GET" "artifacts.list" "/api/experimental/artifacts";
    route "server.experimental" "POST" "artifacts.create" "/api/experimental/artifacts";
    route "server.experimental" "GET" "artifacts.get" "/api/experimental/artifacts/:artifactID";
    route "server.experimental" "PATCH" "artifacts.update" "/api/experimental/artifacts/:artifactID";
    route "server.experimental" "DELETE" "artifacts.delete" "/api/experimental/artifacts/:artifactID";
    route "server.experimental" "GET" "artifacts.view" "/api/experimental/artifacts/:artifactID/view/*";
    route "server.experimental" "POST" "automation.create" "/api/experimental/automation";
    route "server.experimental" "GET" "automation.list" "/api/experimental/automation";
    route "server.experimental" "GET" "automation.get" "/api/experimental/automation/:automationID";
    route "server.experimental" "PATCH" "automation.update" "/api/experimental/automation/:automationID";
    route "server.experimental" "POST" "automation.pause" "/api/experimental/automation/:automationID/pause";
    route "server.experimental" "POST" "automation.resume" "/api/experimental/automation/:automationID/resume";
    route "server.experimental" "POST" "automation.run" "/api/experimental/automation/:automationID/run";
    route "server.experimental" "DELETE" "automation.delete" "/api/experimental/automation/:automationID";
    route "server.experimental" "GET" "blob.list" "/api/experimental/blob";
    route "server.experimental" "POST" "blob.create" "/api/experimental/blob";
    route "server.experimental" "GET" "blob.get" "/api/experimental/blob/:blobID";
    route "server.experimental" "GET" "blob.content" "/api/experimental/blob/:blobID/content";
    route "server.experimental" "PATCH" "blob.update" "/api/experimental/blob/:blobID";
    route "server.experimental" "DELETE" "blob.remove" "/api/experimental/blob/:blobID";
    route "server.command" "GET" "command.list" "/api/command";
    route "server.config" "GET" "config.get" "/api/config";
    route "server.config" "GET" "config.shells" "/api/config/shell";
    route "server.config" "PATCH" "config.update" "/api/experimental/config";
    route "server.credential" "GET" "credential.list" "/api/credential";
    route "server.credential" "POST" "credential.create" "/api/credential";
    route "server.credential" "PATCH" "credential.update" "/api/credential/:credentialID";
    route "server.credential" "POST" "credential.activate" "/api/credential/:credentialID/activate";
    route "server.credential" "DELETE" "credential.remove" "/api/credential/:credentialID";
    route "server.debug" "POST" "debug.heapDump" "/api/debug/heap-dump";
    route "server.debug" "GET" "debug.location" "/api/debug/location";
    route "server.debug" "DELETE" "debug.location.evict" "/api/debug/location";
    route "server.experimental" "GET" "secret.list" "/api/experimental/secret";
    route "server.experimental" "PUT" "secret.set" "/api/experimental/secret";
    route "server.experimental" "DELETE" "secret.remove" "/api/experimental/secret";
    route "server.event" "GET" "event.subscribe" "/api/event";
    route "server.experimental" "GET" "browser.tunnel" "/api/experimental/browser/tunnel";
    route "server.flag" "GET" "experimental.flag.get" "/api/experimental/flag";
    route "server.form" "GET" "form.list" "/api/form";
    route "server.fs" "GET" "fs.read" "/api/fs/read/*";
    route "server.fs" "GET" "fs.list" "/api/fs/list";
    route "server.fs" "GET" "fs.find" "/api/fs/find";
    route "server.fs" "POST" "fs.write" "/api/experimental/fs/write";
    route "server.fs" "POST" "fs.watch" "/api/experimental/fs/watch";
    route "server.fs" "DELETE" "fs.unwatch" "/api/experimental/fs/watch";
    route "server.generate" "POST" "generate.text" "/api/experimental/generate/text";
    route "server.generate" "POST" "generate.textLegacy" "/api/experimental/generate";
    route "server.generate" "POST" "generate.image" "/api/experimental/generate/image";
    route "server.generate" "POST" "generate.speech" "/api/experimental/generate/speech";
    route "server.generate" "POST" "generate.transcription" "/api/experimental/generate/transcription";
    route "server.generate" "POST" "generate.video.create" "/api/experimental/generate/video";
    route "server.generate" "GET" "generate.video.get" "/api/experimental/generate/video/:id";
    route "server.generate" "POST" "generate.decisions" "/api/experimental/generate/decisions";
    route "server.integration" "GET" "integration.list" "/api/integration";
    route "server.integration" "GET" "integration.get" "/api/integration/:integrationID";
    route "server.integration" "POST" "integration.wellknown.add" "/api/experimental/integration/wellknown";
    route "server.integration" "POST" "integration.connect.key" "/api/integration/:integrationID/connect/key";
    route "server.integration" "POST" "integration.connect.external" "/api/integration/:integrationID/connect/external";
    route "server.integration" "POST" "integration.oauth.connect" "/api/integration/:integrationID/connect/oauth";
    route "server.integration" "GET" "integration.oauth.status" "/api/integration/:integrationID/connect/oauth/:attemptID";
    route "server.integration" "POST" "integration.oauth.complete" "/api/integration/:integrationID/connect/oauth/:attemptID/complete";
    route "server.integration" "DELETE" "integration.oauth.cancel" "/api/integration/:integrationID/connect/oauth/:attemptID";
    route "server.integration" "POST" "integration.command.connect" "/api/integration/:integrationID/connect/command";
    route "server.integration" "GET" "integration.command.status" "/api/integration/:integrationID/connect/command/:attemptID";
    route "server.integration" "DELETE" "integration.command.cancel" "/api/integration/:integrationID/connect/command/:attemptID";
    route "server.experimental" "GET" "job.list" "/api/experimental/job";
    route "server.experimental" "POST" "job.cancel" "/api/experimental/job/:id/cancel";
    route "server.location" "GET" "location.get" "/api/location";
    route "server.location" "POST" "location.reload" "/api/location/reload";
    route "server.experimental" "POST" "location.scratch" "/api/experimental/location/scratch";
    route "server.experimental" "GET" "machine.link" "/api/experimental/machine/link";
    route "server.experimental" "GET" "machine.list" "/api/experimental/machine";
    route "server.experimental" "POST" "machine.add" "/api/experimental/machine";
    route "server.experimental" "DELETE" "machine.remove" "/api/experimental/machine/:name";
    route "server.experimental" "POST" "machine.update" "/api/experimental/machine/:name/update";
    route "server.experimental" "POST" "machine.file.ticket" "/api/experimental/machine/file/ticket";
    route "server.experimental" "GET" "machine.file.read" "/api/experimental/machine/file/read";
    route "server.experimental" "GET" "machine.file.list" "/api/experimental/machine/file/list";
    route "server.mcp" "GET" "mcp.list" "/api/mcp";
    route "server.mcp" "PUT" "mcp.add" "/api/experimental/mcp/:server";
    route "server.mcp" "DELETE" "mcp.remove" "/api/experimental/mcp/:server";
    route "server.mcp" "POST" "mcp.connect" "/api/experimental/mcp/:server/connect";
    route "server.mcp" "POST" "mcp.disconnect" "/api/experimental/mcp/:server/disconnect";
    route "server.mcp" "GET" "mcp.resource.catalog" "/api/mcp/resource";
    route "server.mcp" "POST" "mcp.app.resource" "/api/experimental/mcp/:server/app/resource";
    route "server.mcp" "POST" "mcp.app.call" "/api/experimental/mcp/:server/app/call";
    route "server.mcp" "POST" "mcp.clientToken" "/api/experimental/client-mcp/token";
    route "server.mcp" "GET" "mcp.client" "/api/experimental/client-mcp";
    route "server.experimental" "GET" "media.get" "/api/experimental/media/:hash";
    route "server.message" "GET" "session.messages" "/api/session/:sessionID/message";
    route "server.migration" "GET" "migration.v1.status" "/api/experimental/migration/v1";
    route "server.model" "GET" "model.list" "/api/model";
    route "server.model" "GET" "model.default" "/api/model/default";
    route "server.permission" "GET" "permission.request.list" "/api/permission/request";
    route "server.permission" "GET" "permission.saved.list" "/api/permission/saved";
    route "server.permission" "PATCH" "permission.saved.update" "/api/permission/saved/:id";
    route "server.permission" "DELETE" "permission.saved.remove" "/api/permission/saved/:id";
    route "server.permission" "POST" "session.permission.create" "/api/session/:sessionID/permission";
    route "server.permission" "GET" "session.permission.list" "/api/session/:sessionID/permission";
    route "server.permission" "GET" "session.permission.get" "/api/session/:sessionID/permission/:requestID";
    route "server.permission" "POST" "session.permission.reply" "/api/session/:sessionID/permission/:requestID/reply";
    route "server.experimental" "GET" "persistentPty.read" "/api/experimental/session/:sessionID/terminal/read";
    route "server.experimental" "GET" "persistentPty.list" "/api/experimental/session/:sessionID/terminal";
    route "server.experimental" "POST" "persistentPty.create" "/api/experimental/session/:sessionID/terminal";
    route "server.experimental" "POST" "persistentPty.shutdown" "/api/experimental/persistent-pty/shutdown";
    route "server.experimental" "POST" "persistentPty.handoff" "/api/experimental/persistent-pty/handoff";
    route "server.experimental" "GET" "persistentPty.get" "/api/experimental/persistent-pty/:ptyID";
    route "server.experimental" "PUT" "persistentPty.update" "/api/experimental/persistent-pty/:ptyID";
    route "server.experimental" "GET" "persistentPty.snapshot" "/api/experimental/persistent-pty/:ptyID/snapshot";
    route "server.experimental" "DELETE" "persistentPty.remove" "/api/experimental/persistent-pty/:ptyID";
    route "server.experimental" "POST" "persistentPty.connectToken" "/api/experimental/persistent-pty/:ptyID/connect-token";
    route "server.experimental" "GET" "persistentPty.connect" "/api/experimental/persistent-pty/:ptyID/connect";
    route "server.plugin" "GET" "plugin.list" "/api/plugin";
    route "server.plugin" "GET" "plugin.gui" "/api/plugin/gui";
    route "server.plugin" "POST" "plugin.check" "/api/plugin/check";
    route "server.plugin" "POST" "plugin.update" "/api/plugin/update";
    route "server.project" "GET" "project.list" "/api/project";
    route "server.project" "PATCH" "project.update" "/api/project/:projectID";
    route "server.provider" "GET" "provider.list" "/api/provider";
    route "server.provider" "GET" "provider.get" "/api/provider/:providerID";
    route "server.pty" "GET" "pty.list" "/api/pty";
    route "server.pty" "POST" "pty.create" "/api/pty";
    route "server.pty" "GET" "pty.get" "/api/pty/:ptyID";
    route "server.pty" "PUT" "pty.update" "/api/pty/:ptyID";
    route "server.pty" "DELETE" "pty.remove" "/api/pty/:ptyID";
    route "server.pty" "POST" "pty.connectToken" "/api/pty/:ptyID/connect-token";
    route "server.pty" "GET" "pty.connect" "/api/pty/:ptyID/connect";
    route "server.experimental" "GET" "push.get" "/api/experimental/push";
    route "server.experimental" "PUT" "push.device.register" "/api/experimental/push/device/:deviceID";
    route "server.experimental" "DELETE" "push.device.remove" "/api/experimental/push/device/:deviceID";
    route "server.experimental" "PATCH" "push.device.update" "/api/experimental/push/device/:deviceID";
    route "server.experimental" "PUT" "push.device.session.set" "/api/experimental/push/device/:deviceID/session/:sessionID";
    route "server.experimental" "DELETE" "push.device.session.remove" "/api/experimental/push/device/:deviceID/session/:sessionID";
    route "server.experimental" "PUT" "push.session.set" "/api/experimental/push/session/:sessionID";
    route "server.experimental" "DELETE" "push.session.remove" "/api/experimental/push/session/:sessionID";
    route "server.experimental" "PUT" "push.settings.set" "/api/experimental/push/settings";
    route "server.reference" "GET" "reference.list" "/api/reference";
    route "server.rpc" "POST" "rpc.call" "/api/rpc/:rpcID/:method";
    route "server.server" "GET" "server.info" "/api/info";
    route "server.server" "POST" "server.pair" "/api/pair";
    route "server.server" "GET" "server.connect" "/auth/connect/:code";
    route "server.session" "GET" "session.list" "/api/session";
    route "server.session" "GET" "session.stats" "/api/experimental/session/stats";
    route "server.session" "POST" "session.create" "/api/session";
    route "server.session" "POST" "session.import" "/api/experimental/session/import";
    route "server.session" "GET" "session.export" "/api/experimental/session/:sessionID/export";
    route "server.session" "GET" "session.active" "/api/session/active";
    route "server.session" "GET" "session.get" "/api/session/:sessionID";
    route "server.session" "DELETE" "session.remove" "/api/session/:sessionID";
    route "server.session" "POST" "session.fork" "/api/session/:sessionID/fork";
    route "server.session" "POST" "session.switchAgent" "/api/session/:sessionID/agent";
    route "server.session" "POST" "session.switchModel" "/api/session/:sessionID/model";
    route "server.session" "PATCH" "session.update" "/api/session/:sessionID";
    route "server.session" "POST" "session.move" "/api/session/:sessionID/move";
    route "server.session" "POST" "session.prompt" "/api/session/:sessionID/prompt";
    route "server.session" "POST" "session.command" "/api/session/:sessionID/command";
    route "server.session" "POST" "session.skill" "/api/experimental/session/:sessionID/skill";
    route "server.session" "POST" "session.synthetic" "/api/session/:sessionID/synthetic";
    route "server.session" "POST" "session.shell" "/api/session/:sessionID/shell";
    route "server.session" "POST" "session.compact" "/api/session/:sessionID/compact";
    route "server.session" "POST" "session.wait" "/api/experimental/session/:sessionID/wait";
    route "server.session" "POST" "session.revert.stage" "/api/session/:sessionID/revert/stage";
    route "server.session" "DELETE" "session.revert.clear" "/api/session/:sessionID/revert";
    route "server.session" "POST" "session.revert.commit" "/api/session/:sessionID/revert/commit";
    route "server.session" "GET" "session.contextUsage" "/api/experimental/session/:sessionID/context/usage";
    route "server.session" "GET" "session.contextRaw" "/api/experimental/session/:sessionID/context/raw";
    route "server.session" "GET" "session.asset" "/api/experimental/session/:sessionID/asset";
    route "server.session" "GET" "session.context" "/api/session/:sessionID/context";
    route "server.session" "GET" "session.diff" "/api/session/:sessionID/diff";
    route "server.session" "GET" "session.inbox.list" "/api/session/:sessionID/inbox";
    route "server.session" "DELETE" "session.inbox.cancel" "/api/session/:sessionID/inbox/:inboxID";
    route "server.session" "PATCH" "session.inbox.update" "/api/session/:sessionID/inbox/:inboxID";
    route "server.session" "GET" "session.instructions.entry.list" "/api/experimental/session/:sessionID/instructions/entries";
    route "server.session" "PUT" "session.instructions.entry.put" "/api/experimental/session/:sessionID/instructions/entries/:key";
    route "server.session" "DELETE" "session.instructions.entry.remove" "/api/experimental/session/:sessionID/instructions/entries/:key";
    route "server.session" "POST" "session.generate" "/api/session/:sessionID/generate";
    route "server.session" "GET" "session.log" "/api/experimental/session/:sessionID/log";
    route "server.session" "POST" "session.interrupt" "/api/session/:sessionID/interrupt";
    route "server.session" "POST" "session.background" "/api/session/:sessionID/background";
    route "server.session" "GET" "session.message" "/api/session/:sessionID/message/:messageID";
    route "server.session" "GET" "session.form.list" "/api/session/:sessionID/form";
    route "server.session" "POST" "session.form.create" "/api/session/:sessionID/form";
    route "server.session" "GET" "session.form.get" "/api/session/:sessionID/form/:formID";
    route "server.session" "POST" "session.form.reply" "/api/session/:sessionID/form/:formID/reply";
    route "server.session" "DELETE" "session.form.cancel" "/api/session/:sessionID/form/:formID";
    route "server.session" "PUT" "session.environment" "/api/session/:sessionID/environment";
    route "server.session" "POST" "session.view" "/api/session/:sessionID/view";
    route "server.shell" "GET" "shell.list" "/api/shell";
    route "server.shell" "POST" "shell.create" "/api/shell";
    route "server.shell" "GET" "shell.get" "/api/shell/:id";
    route "server.shell" "GET" "shell.output" "/api/shell/:id/output";
    route "server.shell" "DELETE" "shell.remove" "/api/shell/:id";
    route "server.skill" "GET" "skill.list" "/api/skill";
    route "server.skill" "GET" "skill.file" "/api/experimental/skill/:skillID/file/*";
    route "server.experimental" "POST" "space.write" "/api/experimental/space/write";
    route "server.experimental" "POST" "space.sync" "/api/experimental/space/sync";
    route "server.experimental" "POST" "space.subscribe" "/api/experimental/space/subscribe";
    route "server.experimental" "POST" "space.unsubscribe" "/api/experimental/space/unsubscribe";
    route "server.experimental" "POST" "space.reset" "/api/experimental/space/reset";
    route "server.usage" "GET" "usage.limits" "/api/experimental/usage/limits";
    route "server.vcs" "POST" "vcs.init" "/api/vcs/init";
    route "server.vcs" "GET" "vcs.get" "/api/vcs";
    route "server.vcs" "GET" "vcs.base" "/api/vcs/base";
    route "server.vcs" "GET" "vcs.status" "/api/vcs/status";
    route "server.vcs" "GET" "vcs.branch.list" "/api/vcs/branch";
    route "server.vcs" "GET" "vcs.diff" "/api/vcs/diff";
    route "server.voice" "GET" "voice.models" "/api/experimental/voice/models";
    route "server.voice" "POST" "voice.session" "/api/experimental/voice/session";
    route "server.websearch" "GET" "websearch.providers" "/api/websearch/provider";
    route "server.websearch" "POST" "websearch.query" "/api/websearch";
    route "server.worktree" "GET" "worktree.list" "/api/worktree";
    route "server.worktree" "POST" "worktree.create" "/api/worktree";
    route "server.worktree" "DELETE" "worktree.remove" "/api/worktree";
    route "server.worktree" "POST" "worktree.refresh" "/api/worktree/refresh";
  ]

let find_operation operation =
  List.find_opt (fun r -> r.operation = operation) routes

let routes_in_group group = List.filter (fun r -> r.group = group) routes

let split_path path =
  String.split_on_char '/' path |> List.filter (fun s -> s <> "")

(* Match a concrete request path against a route template.
   ":name" captures one segment, a trailing "*" captures the rest
   under the key "*". Returns captured params in path order. *)
let match_template template path =
  let rec go params template path =
    match (template, path) with
    | [], [] -> Some (List.rev params)
    | [ "*" ], rest -> Some (List.rev (("*", String.concat "/" rest) :: params))
    | t :: ts, p :: ps ->
        if String.length t > 0 && t.[0] = ':' then
          go ((String.sub t 1 (String.length t - 1), p) :: params) ts ps
        else if t = p then go params ts ps
        else None
    | _ -> None
  in
  go [] (split_path template) (split_path path)

let match_route ~method_ ~path =
  let path =
    match String.index_opt path '?' with
    | Some i -> String.sub path 0 i
    | None -> path
  in
  List.find_map
    (fun r ->
      if r.method_ <> method_ then None
      else
        match match_template r.path path with
        | Some params -> Some (r, params)
        | None -> None)
    routes

(* Event types on GET /api/event (event.subscribe, SSE).
   session.* are SessionEvent definitions; the rest are the other
   server event definitions the stream carries. Plugin RPC events
   use the open "rpc." prefix. *)
let session_event_types =
  [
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

let other_event_types =
  [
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
    (* schema/session-asset.ts Event.Definitions and
       schema/worktree.ts Event.Definitions, both in
       event-manifest ServerDefinitions. *)
    "session.asset.added";
    "session.asset.updated";
    "session.asset.removed";
    "worktree.updated";
    "worktree.resolved";
  ]

(* schema/durable-event-manifest.ts: SessionEvent durable definitions
   plus Worktree.Event.Resolved. Session durable set is the
   session_event_types above minus the ephemeral delta/progress
   family; see schema/session-event.ts DurableDefinitions. *)
let durable_event_types =
  List.filter
    (fun type_ ->
      not
        (List.mem type_
           [
             "session.usage.updated";
             "session.text.delta";
             "session.reasoning.delta";
             "session.tool.input.delta";
             "session.tool.progress";
             "session.compaction.delta";
           ]))
    session_event_types
  @ [ "worktree.resolved" ]

let is_durable_event_type type_ = List.mem type_ durable_event_types

(* schema/session-event.ts durable version per definition: most
   are version 1 (the shared options), these five are version 2. *)
let durable_version type_ =
  if
    List.mem type_
      [
        "session.deleted";
        "session.forked";
        "session.instructions.updated";
        "session.tool.success";
        "session.tool.failed";
      ]
  then 2
  else 1

let event_types = session_event_types @ other_event_types

let is_event_type type_ =
  List.mem type_ event_types
  || (String.length type_ > 4 && String.sub type_ 0 4 = "rpc.")

(* Tagged errors from packages/protocol/src/errors.ts with their
   httpApiStatus. WorktreeError is defined in groups/worktree.ts. *)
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
