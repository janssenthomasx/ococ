
module T = Tool_namespace
module M = Message
let tmp = match Sys.getenv_opt "TN_TMP" with Some v -> v | None -> "/nonexistent-tn"
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | c when Char.code c < 32 || Char.code c >= 127 ->
        Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
    | c -> Buffer.add_char buf c) s;
  Buffer.contents buf
let line s = print_endline s
let rec show_json = function
  | M.Null -> "null"
  | M.Bool b -> string_of_bool b
  | M.Int i -> string_of_int i
  | M.Float f -> "f" ^ Int64.to_string (Int64.bits_of_float f)
  | M.String s -> "\"" ^ esc s ^ "\""
  | M.Array items -> "[" ^ String.concat "," (List.map show_json items) ^ "]"
  | M.Object fields ->
      "{" ^ String.concat ","
        (List.map (fun (k, v) -> "\"" ^ esc k ^ "\":" ^ show_json v) fields) ^ "}"
let show_def (d : T.definition) =
  Printf.sprintf "%s|%s|%s|%s|%s|%b|%b|%s|%s|%s|%s"
    (esc d.namespace) (esc d.name) (esc d.id) (esc d.description)
    (esc d.permission_action) d.idempotent d.pinned
    (match d.async_ with None -> "-" | Some b -> string_of_bool b)
    (match d.native with None -> "-" | Some j -> show_json j)
    (esc (T.effective_name d)) (esc (T.qualified_path d))
let find path =
  match T.find_path path with Some d -> d | None -> failwith ("no def " ^ path)
let show_issues = function
  | Ok () -> "ok"
  | Error issues ->
      "err[" ^ String.concat ";"
        (List.map (fun (p, m) -> esc p ^ "=" ^ esc m) issues) ^ "]"
let show_result = function Ok () -> "ok" | Error e -> "err:" ^ esc e
let show_requests reqs =
  "[" ^ String.concat ";"
    (List.map (fun (r : T.permission_request) ->
       r.action ^ "(" ^ String.concat "," (List.map esc r.resources) ^ ")save="
       ^ (match r.save with None -> "-"
          | Some ss -> "[" ^ String.concat "," (List.map esc ss) ^ "]")
       ^ "meta=[" ^ String.concat ","
           (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) r.metadata) ^ "]") reqs)
  ^ "]"
let show_target (t : T.perm_target) =
  Printf.sprintf "%s|%s|%s|%s" (esc t.resource) (esc t.always)
    (match t.external_resource with None -> "-" | Some s -> esc s)
    (match t.external_save with None -> "-" | Some s -> esc s)
let entry (provider_id, provider_name, id, name, released, family) : T.model_entry =
  { provider_id; provider_name; id; name; released; family }
let opt_str = function None -> "-" | Some s -> esc s


let sec_definitions () =
  List.iter (fun d -> line ("DEF " ^ show_def d)) T.definitions;
  List.iter (fun (k, v) -> line ("NS " ^ esc k ^ "|" ^ esc v)) T.namespace_descriptions;
  List.iter (fun name ->
    line ("FIND-EFF " ^ esc name ^ " "
      ^ (match T.find_effective name with None -> "-"
         | Some d -> esc (T.qualified_path d))))
    ["opencode_session_rename"; "opencode_worktree_list"; "machine_list";
     "automation_delete"; "opencode_list_mcp_resources"; "nope"; "";
     "opencode.session.rename"];
  List.iter (fun path ->
    line ("FIND-PATH " ^ esc path ^ " "
      ^ (match T.find_path path with None -> "-"
         | Some d -> esc (T.effective_name d))))
    ["opencode.session.rename"; "machine.forward"; "automation.create";
     "opencode.artifact_read"; "nope.x"; ""; "opencode_session_rename"];
  line ("UNAVAILABLE " ^ esc (T.unavailable (find "machine.copy")));
  line ("UNAVAILABLE " ^ esc (T.unavailable (find "opencode.models")))
let sec_enabled () =
  for mask = 0 to 15 do
    let gates : T.gates =
      { machines = mask land 1 <> 0; automations = mask land 2 <> 0;
        artifacts = mask land 4 <> 0; session_search = mask land 8 <> 0 } in
    for local_i = 0 to 1 do
      for local_id_i = 0 to 1 do
        let local = local_i = 1 and local_id = local_id_i = 1 in
        let names =
          T.enabled_definitions ~local ~local_id gates
          |> List.map T.qualified_path in
        line (Printf.sprintf "ENABLED %d %b %b %d %s" mask local local_id
                (List.length names) (String.concat "," names))
      done
    done
  done;
  line ("ALL-GATES " ^ string_of_int
          (List.length (T.enabled_definitions T.all_gates)))

let sec_content_0 () =
  line ("CONTENT renamed " ^ esc (T.renamed_content "ses_1" "New Title"));
  line ("CONTENT moved " ^ esc (T.moved_content "ses_1" "/tmp/x"));
  line ("CONTENT wt-created " ^ esc (T.worktree_created_content "/w/feat"));
  line ("CONTENT wt-removed " ^ esc (T.worktree_removed_content "/w/feat"));
  line ("CONTENT created-prompt " ^ esc (T.session_created_content "ses_2" "/d" ~prompt:true));
  line ("CONTENT created-noprompt " ^ esc (T.session_created_content "ses_2" "/d" ~prompt:false))
let sec_content_1 () =
  line ("CONTENT prompt-delivered " ^ esc (T.prompt_delivered_content "ses_3"));
  line ("CONTENT dir-missing " ^ esc (T.directory_missing "/nope"));
  line ("CONTENT agent " ^ esc (T.agent_cannot_run "build"));
  line ("CONTENT depth " ^ esc (T.depth_limit_reached 3));
  line ("CONTENT depth0 " ^ esc (T.depth_limit_reached 0));
  line ("CONTENT interrupt-err " ^ esc (T.interrupt_self_error))
let sec_content_2 () =
  line ("CONTENT interrupted " ^ esc (T.interrupted_content "ses_4"));
  line ("CONTENT published " ^ esc (T.artifact_published_content ~title:"Site" ~id:"art_1" ~provider:"local" ~url:"https://x/"));
  line ("CONTENT updated " ^ esc (T.artifact_updated_content ~title:"Site" ~id:"art_1" ~url:"https://x/"));
  line ("CONTENT deleted " ^ esc (T.artifact_deleted_content "art_1"));
  line ("CONTENT read-none " ^ esc (T.artifact_read_content ~title:"Site" ~id:"art_1" ~file_count:3 ~omitted:[]));
  line ("CONTENT read-omitted " ^ esc (T.artifact_read_content ~title:"Site" ~id:"art_1" ~file_count:5 ~omitted:[("big.bin", 12345); ("img.png", 0)]))
let sec_content_3 () =
  line ("CONTENT transfer-copy " ^ esc (T.transfer_content ~move:false ~from:"gpu:/a" ~to_:"/b"));
  line ("CONTENT transfer-move " ^ esc (T.transfer_content ~move:true ~from:"/a" ~to_:"gpu:/b"));
  line ("CONTENT forward " ^ esc (T.forward_content ~from_machine:"gpu" ~from_port:8080 ~to_machine:"cpu" ~to_port:9090 ~id:"fwd_1"));
  line ("CONTENT aut-deleted " ^ esc (T.automation_deleted_content "aut_1"));
  line ("CONTENT mcp-notconn " ^ esc (T.mcp_not_connected "srv"));
  line ("CONTENT mcp-events-notconn " ^ esc (T.mcp_events_not_connected "srv"))
let sec_content_4 () =
  line ("CONTENT wt-fail-Directory_unavailable " ^ esc (T.worktree_remove_failure ~directory:"/w/x" ~kind:`Directory_unavailable ()));
  line ("CONTENT wt-fail-Invalid_directory " ^ esc (T.worktree_remove_failure ~directory:"/w/x" ~kind:`Invalid_directory ()));
  line ("CONTENT wt-fail-Force_required " ^ esc (T.worktree_remove_failure ~directory:"/w/x" ~kind:`Force_required ()));
  line ("CONTENT wt-fail-Other " ^ esc (T.worktree_remove_failure ~directory:"/w/x" ~kind:`Other ()));
  line ("CONTENT wt-fail-strategy " ^ esc (T.worktree_remove_failure ~directory:"/w/x" ~kind:`Strategy_unavailable ~strategy:"git" ()));
  line ("CONTENT wt-fail-strategy-none " ^ esc (T.worktree_remove_failure ~directory:"/w/x" ~kind:`Strategy_unavailable ()))
let sec_content_5 () =
  line ("CONTENT mcp-visible-ui://app " ^ esc (string_of_bool (T.mcp_visible "ui://app")));
  line ("CONTENT mcp-visible-skill://x " ^ esc (string_of_bool (T.mcp_visible "skill://x")));
  line ("CONTENT mcp-visible-https://x " ^ esc (string_of_bool (T.mcp_visible "https://x")));
  line ("CONTENT mcp-visible-ui:/x " ^ esc (string_of_bool (T.mcp_visible "ui:/x")));
  line ("CONTENT mcp-visible-UI://x " ^ esc (string_of_bool (T.mcp_visible "UI://x")));
  line ("CONTENT mcp-visible- " ^ esc (string_of_bool (T.mcp_visible "")))
let sec_artdesc_0 () =
  line ("ARTDESC none " ^ esc (T.artifact_create_description ~default_provider:(("local", ["files"; "kv"], ["public"]), "Local disk.") ~others:[]));
  line ("ARTDESC others " ^ esc (T.artifact_create_description ~default_provider:(("local", [], []), "Local.") ~others:[("cloud", ["sqlite"; "blob"], ["private"; "public"]); ("edge", ["kv"], ["public"])]))
let sec_trim_0 () =
  line ("TRIM 0 " ^ esc (T.trim "  hi  "));
  line ("TRIM 1 " ^ esc (T.trim "\t\n hi \r\x0c"));
  line ("TRIM 2 " ^ esc (T.trim "\xc2\xa0hi\xc2\xa0"));
  line ("TRIM 3 " ^ esc (T.trim "\xe3\x80\x80hi\xe3\x80\x80"));
  line ("TRIM 4 " ^ esc (T.trim " \xc2\xa0 hi \xe3\x80\x80 "));
  line ("TRIM 5 " ^ esc (T.trim "\xc2\xa0\xe3\x80\x80"))
let sec_trim_1 () =
  line ("TRIM 6 " ^ esc (T.trim "\xc2\xa0 x \xc2\xa0 y \xc2\xa0"));
  line ("TRIM 7 " ^ esc (T.trim "x\xc2\xa0y"));
  line ("TRIM 8 " ^ esc (T.trim ""));
  line ("TRIM 9 " ^ esc (T.trim "   "));
  line ("CLIP 0 " ^ esc (T.clip ""));
  line ("CLIP 1 " ^ esc (T.clip "short"))
let sec_trim_2 () =
  line ("CLIP 2 " ^ esc (T.clip "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"));
  line ("CLIP 3 " ^ esc (T.clip "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"));
  line ("CLIP 4 " ^ esc (T.clip "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"));
  line ("CLIP 5 " ^ esc (T.clip "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"));
  line ("CLIP 6 " ^ esc (T.clip "\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad"));
  line ("CLIP 7 " ^ esc (T.clip "\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad"))
let sec_trim_3 () =
  line ("CLIP 8 " ^ esc (T.clip "\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad"));
  line ("CLIP 9 " ^ esc (T.clip "\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80"));
  line ("CLIP 10 " ^ esc (T.clip "\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80"));
  line ("CLIP 11 " ^ esc (T.clip "\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80"));
  line ("CLIP 12 " ^ esc (T.clip "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\xf0\x9f\x98\x80"));
  line ("CLIP 13 " ^ esc (T.clip "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\xf0\x9f\x98\x80"))
let sec_trim_4 () =
  line ("CLIP 14 " ^ esc (T.clip "\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9\xc3\xa9"));
  line ("CLIP 15 " ^ esc (T.clip "ab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbfab\xc3\xbf"))
let sec_machine_0 () =
  line ("MACHINE 0 " ^ opt_str (T.machine_of_path "gpu:~/data.bin"));
  line ("MACHINE 1 " ^ opt_str (T.machine_of_path "gpu:/tmp/x"));
  line ("MACHINE 2 " ^ opt_str (T.machine_of_path "gpu:relative"));
  line ("MACHINE 3 " ^ opt_str (T.machine_of_path "gpu:"));
  line ("MACHINE 4 " ^ opt_str (T.machine_of_path "gpu://host/x"));
  line ("MACHINE 5 " ^ opt_str (T.machine_of_path "local:~/x"))
let sec_machine_1 () =
  line ("MACHINE 6 " ^ opt_str (T.machine_of_path "local:/x"));
  line ("MACHINE 7 " ^ opt_str (T.machine_of_path "/tmp/x"));
  line ("MACHINE 8 " ^ opt_str (T.machine_of_path "~/x"));
  line ("MACHINE 9 " ^ opt_str (T.machine_of_path "a:/x"));
  line ("MACHINE 10 " ^ opt_str (T.machine_of_path "ab:/x"));
  line ("MACHINE 11 " ^ opt_str (T.machine_of_path "a-b:/x"))
let sec_machine_2 () =
  line ("MACHINE 12 " ^ opt_str (T.machine_of_path "-ab:/x"));
  line ("MACHINE 13 " ^ opt_str (T.machine_of_path "GPU:/x"));
  line ("MACHINE 14 " ^ opt_str (T.machine_of_path "gpu2:C:/x"));
  line ("MACHINE 15 " ^ opt_str (T.machine_of_path "gpu:C:\\x"));
  line ("MACHINE 16 " ^ opt_str (T.machine_of_path "gpu:c:/x"));
  line ("MACHINE 17 " ^ opt_str (T.machine_of_path "gpu:~/"))
let sec_machine_3 () =
  line ("MACHINE 18 " ^ opt_str (T.machine_of_path "g:/x"));
  line ("MACHINE 19 " ^ opt_str (T.machine_of_path "gpu-:/x"));
  line ("MACHINE 20 " ^ opt_str (T.machine_of_path "9gpu:/x"));
  line ("MACHINE 21 " ^ opt_str (T.machine_of_path "gpu_1:/x"));
  line ("MACHINE 22 " ^ opt_str (T.machine_of_path "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx:/x"));
  line ("MACHINE 23 " ^ opt_str (T.machine_of_path "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx:/x"))
let sec_machine_4 () =
  line ("MACHINE 24 " ^ opt_str (T.machine_of_path "gpu:~user/x"));
  line ("MACHINE 25 " ^ opt_str (T.machine_of_path "gpu:.hidden"));
  line ("MACHINE 26 " ^ opt_str (T.machine_of_path ""));
  line ("MACHINE 27 " ^ opt_str (T.machine_of_path ":"));
  line ("MACHINE 28 " ^ opt_str (T.machine_of_path "::/x"));
  line ("MACHINE 29 " ^ opt_str (T.machine_of_path "gpu:/a:b"))
let sec_machine_5 () =
  line ("MACHINE 30 " ^ opt_str (T.machine_of_path "host-name-1:~/a b"));
  line ("MACHINE 31 " ^ opt_str (T.machine_of_path "lo:/x"));
  line ("MACHINE 32 " ^ opt_str (T.machine_of_path "localx:/x"));
  line ("TRANSFER 0 " ^ show_result (T.transfer_check ~from:"gpu:/a" ~to_:"/b"));
  line ("TRANSFER 1 " ^ show_result (T.transfer_check ~from:"/a" ~to_:"gpu:/b"));
  line ("TRANSFER 2 " ^ show_result (T.transfer_check ~from:"gpu:/a" ~to_:"cpu:/b"))
let sec_machine_6 () =
  line ("TRANSFER 3 " ^ show_result (T.transfer_check ~from:"gpu:/a" ~to_:"gpu:/b"));
  line ("TRANSFER 4 " ^ show_result (T.transfer_check ~from:"/a" ~to_:"/b"));
  line ("TRANSFER 5 " ^ show_result (T.transfer_check ~from:"local:/a" ~to_:"/b"));
  line ("TRANSFER 6 " ^ show_result (T.transfer_check ~from:"local:/a" ~to_:"gpu:/b"));
  line ("TRANSFER 7 " ^ show_result (T.transfer_check ~from:"~/a" ~to_:"gpu:~/b"))
let sec_summary_0 () =
  line ("SUMMARY 0 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_1")); ("name", (M.String "daily")); ("trigger", (M.Object [("type", (M.String "cron")); ("cron", (M.String "0 * * * *"))])); ("tz", (M.String "Asia/Shanghai")); ("status", (M.String "active")); ("nextDueAt", (M.String "2026-01-02")); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "do it")); ("to", (M.Object [("session", (M.String "ses_9"))]))]))])));
  line ("SUMMARY 1 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_2")); ("name", (M.String "once")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("tz", (M.String "UTC")); ("status", (M.String "paused")); ("expires", (M.String "2027")); ("timeout", (M.String "5m")); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "go")); ("to", (M.Object [("subagent", (M.String "explore")); ("model", (M.String "openai/gpt-5#fast"))]))])); ("lastOutput", (M.String "done \"ok\"\nline2"))])));
  line ("SUMMARY 2 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_3")); ("name", (M.String "ev")); ("trigger", (M.Object [("type", (M.String "event")); ("server", (M.String "srv")); ("event", (M.String "push")); ("args", (M.Object [("x", (M.Int (1)))]))])); ("tz", (M.String "")); ("status", (M.String "")); ("action", (M.Object [("type", (M.String "shell")); ("command", (M.String "ls"))]))])));
  line ("SUMMARY 3 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_4")); ("name", (M.String "code")); ("trigger", (M.Object [("type", (M.String "every")); ("every", (M.String "1h"))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "\n\n  tools.x()  \nmore"))]))])));
  line ("SUMMARY 4 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_5")); ("name", (M.String "empty-code")); ("trigger", (M.Object [("type", (M.String "weird"))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "\n \n"))]))])));
  line ("SUMMARY 5 " ^ esc (T.automation_summary (M.Object [])))
let sec_summary_1 () =
  line ("SUMMARY 6 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_6")); ("name", (M.String "long")); ("trigger", (M.Object [("type", (M.String "every")); ("every", (M.String "1h"))])); ("status", (M.String "active")); ("action", (M.Object [("type", (M.String "shell")); ("command", (M.String "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"))]))])));
  line ("SUMMARY 7 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_7")); ("name", (M.String "uni")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("status", (M.String "active")); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad\xe4\xb8\xad"))]))])));
  line ("SUMMARY 8 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_8")); ("name", (M.String "emoji")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("status", (M.String "active")); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80")); ("to", (M.Object [("subagent", (M.String "a"))]))]))])));
  line ("SUMMARY 9 " ^ esc (T.automation_summary (M.Object [("id", (M.String "aut_9")); ("name", (M.String "nosub")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "hi")); ("to", (M.Object []))]))])));
  line ("CHANGED " ^ esc (T.automation_changed_content "Created" (M.Object [("id", (M.String "aut_1")); ("name", (M.String "daily")); ("trigger", (M.Object [("type", (M.String "cron")); ("cron", (M.String "0 * * * *"))])); ("tz", (M.String "Asia/Shanghai")); ("status", (M.String "active")); ("nextDueAt", (M.String "2026-01-02")); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "do it")); ("to", (M.Object [("session", (M.String "ses_9"))]))]))])));
  line ("LIST empty " ^ esc (T.automation_list_content ~now:"2026-01-01T00:00:00Z" []))
let sec_summary_2 () =
  line ("LIST two " ^ esc (T.automation_list_content ~now:"now!" [(M.Object [("id", (M.String "aut_1")); ("name", (M.String "daily")); ("trigger", (M.Object [("type", (M.String "cron")); ("cron", (M.String "0 * * * *"))])); ("tz", (M.String "Asia/Shanghai")); ("status", (M.String "active")); ("nextDueAt", (M.String "2026-01-02")); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "do it")); ("to", (M.Object [("session", (M.String "ses_9"))]))]))]); (M.Object [("id", (M.String "aut_3")); ("name", (M.String "ev")); ("trigger", (M.Object [("type", (M.String "event")); ("server", (M.String "srv")); ("event", (M.String "push")); ("args", (M.Object [("x", (M.Int (1)))]))])); ("tz", (M.String "")); ("status", (M.String "")); ("action", (M.Object [("type", (M.String "shell")); ("command", (M.String "ls"))]))])]))
let sec_models_0 () =
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:None ~all:false ~limit:10 ~offset:0 [entry ("openai", "OpenAI", "gpt-5", "GPT-5", 20250807, (Some "gpt")); entry ("openai", "OpenAI", "gpt-4", "GPT-4", 20230314, (Some "gpt")); entry ("anthropic", "Anthropic", "claude-4", "Claude 4", 20250522, (Some "claude")); entry ("anthropic", "Anthropic", "claude-3", "Claude 3", 20240304, (Some "claude")); entry ("local", "Local", "llama", "Llama", 20240000, None)] in line ("MODELS browse total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:None ~all:true ~limit:10 ~offset:0 [entry ("openai", "OpenAI", "gpt-5", "GPT-5", 20250807, (Some "gpt")); entry ("openai", "OpenAI", "gpt-4", "GPT-4", 20230314, (Some "gpt"))] in line ("MODELS browse-all total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:(Some "anthropic") ~query:None ~provider:None ~all:true ~limit:10 ~offset:0 [entry ("openai", "OpenAI", "gpt-5", "GPT-5", 20250807, None); entry ("anthropic", "Anthropic", "claude-4", "Claude 4", 20250522, None); entry ("zeta", "Zeta", "z1", "Z One", 20260101, None)] in line ("MODELS own-first total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:(Some "openai") ~query:(Some "gpt 5") ~provider:None ~all:false ~limit:10 ~offset:0 [entry ("openai", "OpenAI", "gpt-5", "GPT-5", 20250807, (Some "gpt")); entry ("openai", "OpenAI", "gpt-4", "GPT-4", 20230314, (Some "gpt")); entry ("anthropic", "Anthropic", "claude-4", "Claude 4", 20250522, (Some "claude"))] in line ("MODELS query total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:(Some "  GPT\t5\n") ~provider:None ~all:false ~limit:10 ~offset:0 [entry ("openai", "OpenAI", "gpt-5", "GPT-5", 20250807, (Some "gpt")); entry ("openai", "OpenAI", "gpt-4o", "GPT-4o", 20240513, (Some "gpt"))] in line ("MODELS query-tabs total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:(Some "ANTHROPIC") ~all:true ~limit:10 ~offset:0 [entry ("openai", "OpenAI", "gpt-5", "GPT-5", 20250807, None); entry ("anthropic", "Anthropic", "claude-4", "Claude 4", 20250522, None)] in line ("MODELS provider-name total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page))
let sec_models_1 () =
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:(Some "OpenAI") ~all:true ~limit:10 ~offset:0 [entry ("openai", "Something", "gpt-5", "GPT-5", 20250807, None)] in line ("MODELS provider-id-case total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:None ~all:true ~limit:2 ~offset:1 [entry ("a", "A", "m1", "M1", 3, None); entry ("a", "A", "m2", "M2", 2, None); entry ("a", "A", "m3", "M3", 1, None); entry ("b", "B", "m4", "M4", 9, None)] in line ("MODELS page total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:None ~all:true ~limit:2 ~offset:10 [entry ("a", "A", "m1", "M1", 3, None)] in line ("MODELS page-past total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:None ~all:true ~limit:0 ~offset:0 [entry ("a", "A", "m1", "M1", 3, None)] in line ("MODELS page-zero-limit total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:None ~all:false ~limit:10 ~offset:0 [entry ("a", "A", "m1", "M1", 5, (Some "fam")); entry ("a", "A", "m2", "M2", 5, (Some "fam")); entry ("a", "A", "m3", "M3", 4, (Some "fam")); entry ("b", "B", "m4", "M4", 4, (Some "fam"))] in line ("MODELS family-tie total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:(Some "x") ~provider:None ~all:false ~limit:10 ~offset:0 [] in line ("MODELS empty total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page))
let sec_models_2 () =
  let (page,total,next) = T.models_search ~own:None ~query:(Some "zzz") ~provider:None ~all:false ~limit:10 ~offset:0 [entry ("a", "A", "m1", "M1", 3, None)] in line ("MODELS query-nomatch total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page));
  let (page,total,next) = T.models_search ~own:None ~query:None ~provider:None ~all:true ~limit:10 ~offset:0 [entry ("a", "A", "first", "First", 5, None); entry ("a", "A", "second", "Second", 5, None); entry ("a", "A", "third", "Third", 5, None)] in line ("MODELS stable total=" ^ string_of_int total ^ " next=" ^ (match next with None -> "-" | Some n -> string_of_int n) ^ " page=" ^ String.concat "," (List.map (fun (e:T.model_entry) -> e.provider_id ^ "/" ^ e.id) page))
let sec_models_out_0 () =
  line ("MODELS-OUT basic " ^ show_json (T.models_output_json ~own:(Some "anthropic") ~query:None ~provider:None ~all:true ~limit:10 ~offset:0 [(entry ("openai", "OpenAI", "gpt-5", "GPT-5", 20250807, None), ["fast"; "deep"], (M.Object [("input", (M.Float (1.25))); ("output", (M.Int (10)))]), "active"); (entry ("anthropic", "Anthropic", "claude-4", "Claude 4", 20250522, None), [], (M.Null), "active"); (entry ("openai", "OpenAI", "gpt-4", "GPT-4", 20230314, None), ["mini"], (M.Object [("free", (M.Bool true))]), "deprecated")]));
  line ("MODELS-OUT paged " ^ show_json (T.models_output_json ~own:None ~query:None ~provider:None ~all:true ~limit:1 ~offset:1 [(entry ("a", "A", "m1", "M1", 3, None), [], (M.Int (0)), "s1"); (entry ("a", "A", "m2", "M2", 2, None), ["v"], (M.String "cost?"), "s2"); (entry ("b", "B", "m3", "M3", 9, None), [], (M.Array [(M.Int (1)); (M.Float (2.5))]), "s3")]));
  line ("MODELS-OUT dup-id " ^ show_json (T.models_output_json ~own:None ~query:None ~provider:None ~all:true ~limit:10 ~offset:0 [(entry ("a", "A", "m1", "First", 5, None), ["one"], (M.Int (1)), "s1"); (entry ("a", "A", "m1", "Second", 5, None), ["two"], (M.Int (2)), "s2")]));
  line ("MODELS-OUT empty " ^ show_json (T.models_output_json ~own:None ~query:None ~provider:None ~all:false ~limit:10 ~offset:0 []))
let sec_decode_0 () =
  line ("DECODE opencode.session.rename empty " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [])));
  line ("DECODE opencode.session.rename ok " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("title", (M.String "Hi"))])));
  line ("DECODE opencode.session.rename empty-title " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("title", (M.String ""))])));
  line ("DECODE opencode.session.rename blank-title " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("title", (M.String "  "))])));
  line ("DECODE opencode.session.rename title-num " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("title", (M.Int (3)))])));
  line ("DECODE opencode.session.rename ses-ok " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("sessionID", (M.String "ses_abc")); ("title", (M.String "T"))])))
let sec_decode_1 () =
  line ("DECODE opencode.session.rename ses-bad " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("sessionID", (M.String "xyz")); ("title", (M.String "T"))])));
  line ("DECODE opencode.session.rename ses-num " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("sessionID", (M.Int (1))); ("title", (M.String "T"))])));
  line ("DECODE opencode.session.rename root-arr " ^ show_issues (T.decode (find "opencode.session.rename") (M.Array [])));
  line ("DECODE opencode.session.rename root-str " ^ show_issues (T.decode (find "opencode.session.rename") (M.String "x")));
  line ("DECODE opencode.session.rename root-null " ^ show_issues (T.decode (find "opencode.session.rename") (M.Null)));
  line ("DECODE opencode.session.rename extra " ^ show_issues (T.decode (find "opencode.session.rename") (M.Object [("title", (M.String "T")); ("zzz", (M.Int (1)))])))
let sec_decode_2 () =
  line ("DECODE opencode.session.move ok " ^ show_issues (T.decode (find "opencode.session.move") (M.Object [("directory", (M.String "/tmp"))])));
  line ("DECODE opencode.session.move empty-dir " ^ show_issues (T.decode (find "opencode.session.move") (M.Object [("directory", (M.String ""))])));
  line ("DECODE opencode.session.move missing " ^ show_issues (T.decode (find "opencode.session.move") (M.Object [])));
  line ("DECODE opencode.session.move ses-bad " ^ show_issues (T.decode (find "opencode.session.move") (M.Object [("sessionID", (M.String "no")); ("directory", (M.String "/x"))])));
  line ("DECODE opencode.worktree_create ok " ^ show_issues (T.decode (find "opencode.worktree_create") (M.Object [("name", (M.String "feat"))])));
  line ("DECODE opencode.worktree_create blank " ^ show_issues (T.decode (find "opencode.worktree_create") (M.Object [("name", (M.String " \t "))])))
let sec_decode_3 () =
  line ("DECODE opencode.worktree_create nbsp-blank " ^ show_issues (T.decode (find "opencode.worktree_create") (M.Object [("name", (M.String "\xc2\xa0"))])));
  line ("DECODE opencode.worktree_create missing " ^ show_issues (T.decode (find "opencode.worktree_create") (M.Object [])));
  line ("DECODE opencode.worktree_create num " ^ show_issues (T.decode (find "opencode.worktree_create") (M.Object [("name", (M.Int (2)))])));
  line ("DECODE opencode.worktree_list any " ^ show_issues (T.decode (find "opencode.worktree_list") (M.Object [("x", (M.Int (1)))])));
  line ("DECODE machine.list any " ^ show_issues (T.decode (find "machine.list") (M.Object [])));
  line ("DECODE automation.list root-num " ^ show_issues (T.decode (find "automation.list") (M.Int (5))))
let sec_decode_4 () =
  line ("DECODE opencode.worktree_remove ok " ^ show_issues (T.decode (find "opencode.worktree_remove") (M.Object [("directory", (M.String "/w")); ("force", (M.Bool true))])));
  line ("DECODE opencode.worktree_remove force-str " ^ show_issues (T.decode (find "opencode.worktree_remove") (M.Object [("directory", (M.String "/w")); ("force", (M.String "yes"))])));
  line ("DECODE opencode.worktree_remove empty " ^ show_issues (T.decode (find "opencode.worktree_remove") (M.Object [("directory", (M.String ""))])));
  line ("DECODE opencode.models ok " ^ show_issues (T.decode (find "opencode.models") (M.Object [("query", (M.String "gpt")); ("provider", (M.String "openai")); ("type", (M.String "chat")); ("all", (M.Bool true)); ("limit", (M.Int (10))); ("offset", (M.Int (0)))])));
  line ("DECODE opencode.models limit0 " ^ show_issues (T.decode (find "opencode.models") (M.Object [("limit", (M.Int (0)))])));
  line ("DECODE opencode.models limit101 " ^ show_issues (T.decode (find "opencode.models") (M.Object [("limit", (M.Int (101)))])))
let sec_decode_5 () =
  line ("DECODE opencode.models limit100 " ^ show_issues (T.decode (find "opencode.models") (M.Object [("limit", (M.Int (100)))])));
  line ("DECODE opencode.models limit-float " ^ show_issues (T.decode (find "opencode.models") (M.Object [("limit", (M.Float (5.0)))])));
  line ("DECODE opencode.models limit-frac " ^ show_issues (T.decode (find "opencode.models") (M.Object [("limit", (M.Float (5.5)))])));
  line ("DECODE opencode.models limit-str " ^ show_issues (T.decode (find "opencode.models") (M.Object [("limit", (M.String "5"))])));
  line ("DECODE opencode.models offset-neg " ^ show_issues (T.decode (find "opencode.models") (M.Object [("offset", (M.Int (-1)))])));
  line ("DECODE opencode.models offset-float-neg " ^ show_issues (T.decode (find "opencode.models") (M.Object [("offset", (M.Float (-2.0)))])))
let sec_decode_6 () =
  line ("DECODE opencode.models type-bad " ^ show_issues (T.decode (find "opencode.models") (M.Object [("type", (M.String "audio"))])));
  line ("DECODE opencode.models type-num " ^ show_issues (T.decode (find "opencode.models") (M.Object [("type", (M.Int (1)))])));
  line ("DECODE opencode.models all-num " ^ show_issues (T.decode (find "opencode.models") (M.Object [("all", (M.Int (1)))])));
  line ("DECODE opencode.models query-num " ^ show_issues (T.decode (find "opencode.models") (M.Object [("query", (M.Bool false))])));
  line ("DECODE opencode.models both-bad " ^ show_issues (T.decode (find "opencode.models") (M.Object [("limit", (M.Int (0))); ("offset", (M.Int (-3))); ("type", (M.String "x"))])));
  line ("DECODE opencode.session.create ok " ^ show_issues (T.decode (find "opencode.session.create") (M.Object [("title", (M.String "t")); ("directory", (M.String "/d")); ("agent", (M.String "a")); ("model", (M.String "p/m")); ("prompt", (M.String "hi"))])))
let sec_decode_7 () =
  line ("DECODE opencode.session.create empty-fields " ^ show_issues (T.decode (find "opencode.session.create") (M.Object [("title", (M.String "")); ("agent", (M.String ""))])));
  line ("DECODE opencode.session.create num " ^ show_issues (T.decode (find "opencode.session.create") (M.Object [("model", (M.Int (1)))])));
  line ("DECODE opencode.session.prompt ok " ^ show_issues (T.decode (find "opencode.session.prompt") (M.Object [("sessionID", (M.String "ses_1")); ("text", (M.String "hi")); ("queue", (M.Bool true))])));
  line ("DECODE opencode.session.prompt missing " ^ show_issues (T.decode (find "opencode.session.prompt") (M.Object [])));
  line ("DECODE opencode.session.prompt empty-text " ^ show_issues (T.decode (find "opencode.session.prompt") (M.Object [("sessionID", (M.String "ses_1")); ("text", (M.String ""))])));
  line ("DECODE opencode.session.prompt queue-num " ^ show_issues (T.decode (find "opencode.session.prompt") (M.Object [("sessionID", (M.String "ses_1")); ("text", (M.String "x")); ("queue", (M.Int (0)))])))
let sec_decode_8 () =
  line ("DECODE opencode.session.search ok " ^ show_issues (T.decode (find "opencode.session.search") (M.Object [("query", (M.String "q")); ("scope", (M.String "all")); ("limit", (M.Int (-5))); ("offset", (M.Int (2))); ("subagents", (M.Bool false))])));
  line ("DECODE opencode.session.search scope-bad " ^ show_issues (T.decode (find "opencode.session.search") (M.Object [("scope", (M.String "mine"))])));
  line ("DECODE opencode.session.search limit-frac " ^ show_issues (T.decode (find "opencode.session.search") (M.Object [("limit", (M.Float (1.5)))])));
  line ("DECODE opencode.session.search ses-bad " ^ show_issues (T.decode (find "opencode.session.search") (M.Object [("sessionID", (M.String "x"))])));
  line ("DECODE opencode.session.search dir-num " ^ show_issues (T.decode (find "opencode.session.search") (M.Object [("directory", (M.Int (1)))])));
  line ("DECODE opencode.session.read ok " ^ show_issues (T.decode (find "opencode.session.read") (M.Object [("sessionID", (M.String "ses_1")); ("messageID", (M.String "msg_9")); ("direction", (M.String "before")); ("limit", (M.Int (3))); ("full", (M.Bool true))])))
let sec_decode_9 () =
  line ("DECODE opencode.session.read msg-bad " ^ show_issues (T.decode (find "opencode.session.read") (M.Object [("sessionID", (M.String "ses_1")); ("messageID", (M.String "m9"))])));
  line ("DECODE opencode.session.read dir-bad " ^ show_issues (T.decode (find "opencode.session.read") (M.Object [("sessionID", (M.String "ses_1")); ("direction", (M.String "sideways"))])));
  line ("DECODE opencode.session.read missing " ^ show_issues (T.decode (find "opencode.session.read") (M.Object [])));
  line ("DECODE opencode.session.read limit-str " ^ show_issues (T.decode (find "opencode.session.read") (M.Object [("sessionID", (M.String "ses_1")); ("limit", (M.String "3"))])));
  line ("DECODE opencode.session.interrupt ok " ^ show_issues (T.decode (find "opencode.session.interrupt") (M.Object [("sessionID", (M.String "ses_1"))])));
  line ("DECODE opencode.session.interrupt bad " ^ show_issues (T.decode (find "opencode.session.interrupt") (M.Object [("sessionID", (M.String "abc"))])))
let sec_decode_10 () =
  line ("DECODE opencode.session.interrupt missing " ^ show_issues (T.decode (find "opencode.session.interrupt") (M.Object [])));
  line ("DECODE opencode.artifact_create files " ^ show_issues (T.decode (find "opencode.artifact_create") (M.Object [("title", (M.String "T")); ("files", (M.Object [("a.html", (M.String "<p>")); ("b.txt", (M.String "x"))]))])));
  line ("DECODE opencode.artifact_create dir " ^ show_issues (T.decode (find "opencode.artifact_create") (M.Object [("title", (M.String "T")); ("directory", (M.String "/d")); ("entry", (M.String "index.html")); ("provider", (M.String "p")); ("visibility", (M.String "public"))])));
  line ("DECODE opencode.artifact_create vis-bad " ^ show_issues (T.decode (find "opencode.artifact_create") (M.Object [("title", (M.String "T")); ("visibility", (M.String "friends"))])));
  line ("DECODE opencode.artifact_create files-num " ^ show_issues (T.decode (find "opencode.artifact_create") (M.Object [("title", (M.String "T")); ("files", (M.Object [("a", (M.Int (1))); ("b", (M.Null))]))])));
  line ("DECODE opencode.artifact_create files-arr " ^ show_issues (T.decode (find "opencode.artifact_create") (M.Object [("title", (M.String "T")); ("files", (M.Array [(M.String "a")]))])))
let sec_decode_11 () =
  line ("DECODE opencode.artifact_create missing-title " ^ show_issues (T.decode (find "opencode.artifact_create") (M.Object [("files", (M.Object []))])));
  line ("DECODE opencode.artifact_create title-empty " ^ show_issues (T.decode (find "opencode.artifact_create") (M.Object [("title", (M.String ""))])));
  line ("DECODE opencode.artifact_read ok " ^ show_issues (T.decode (find "opencode.artifact_read") (M.Object [("id", (M.String "art_1"))])));
  line ("DECODE opencode.artifact_read bad " ^ show_issues (T.decode (find "opencode.artifact_read") (M.Object [("id", (M.String "x1"))])));
  line ("DECODE opencode.artifact_delete missing " ^ show_issues (T.decode (find "opencode.artifact_delete") (M.Object [])));
  line ("DECODE opencode.artifact_update ok " ^ show_issues (T.decode (find "opencode.artifact_update") (M.Object [("id", (M.String "art_1")); ("title", (M.String "N")); ("files", (M.Object [("a", (M.String "1"))])); ("entry", (M.String "e"))])))
let sec_decode_12 () =
  line ("DECODE opencode.artifact_update bad " ^ show_issues (T.decode (find "opencode.artifact_update") (M.Object [("id", (M.String "zz")); ("directory", (M.Int (2)))])));
  line ("DECODE opencode.list_mcp_resources ok " ^ show_issues (T.decode (find "opencode.list_mcp_resources") (M.Object [("server", (M.String "s"))])));
  line ("DECODE opencode.list_mcp_resources num " ^ show_issues (T.decode (find "opencode.list_mcp_resources") (M.Object [("server", (M.Int (1)))])));
  line ("DECODE opencode.read_mcp_resource ok " ^ show_issues (T.decode (find "opencode.read_mcp_resource") (M.Object [("server", (M.String "s")); ("uri", (M.String "skill://x"))])));
  line ("DECODE opencode.read_mcp_resource missing " ^ show_issues (T.decode (find "opencode.read_mcp_resource") (M.Object [("server", (M.String "s"))])));
  line ("DECODE opencode.list_mcp_events missing " ^ show_issues (T.decode (find "opencode.list_mcp_events") (M.Object [])))
let sec_decode_13 () =
  line ("DECODE machine.copy ok " ^ show_issues (T.decode (find "machine.copy") (M.Object [("from", (M.String "gpu:~/a")); ("to", (M.String "/tmp/b"))])));
  line ("DECODE machine.copy missing-to " ^ show_issues (T.decode (find "machine.copy") (M.Object [("from", (M.String "gpu:~/a"))])));
  line ("DECODE machine.move num " ^ show_issues (T.decode (find "machine.move") (M.Object [("from", (M.Int (1))); ("to", (M.String "x"))])));
  line ("DECODE machine.forward ok " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu")); ("port", (M.Int (8080)))])); ("to", (M.Object [("machine", (M.String "cpu-1")); ("port", (M.Int (65535)))]))])));
  line ("DECODE machine.forward port0 " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu")); ("port", (M.Int (0)))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Int (70000)))]))])));
  line ("DECODE machine.forward port-float " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu")); ("port", (M.Float (80.0)))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Float (81.5)))]))])))
let sec_decode_14 () =
  line ("DECODE machine.forward local " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "local")); ("port", (M.Int (1)))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Int (2)))]))])));
  line ("DECODE machine.forward bad-name " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "GPU")); ("port", (M.Int (1)))])); ("to", (M.Object [("machine", (M.String "a")); ("port", (M.Int (2)))]))])));
  line ("DECODE machine.forward long-name " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")); ("port", (M.Int (1)))])); ("to", (M.Object [("machine", (M.String "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")); ("port", (M.Int (2)))]))])));
  line ("DECODE machine.forward missing-side " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu")); ("port", (M.Int (1)))]))])));
  line ("DECODE machine.forward side-str " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.String "gpu:80")); ("to", (M.Object [("machine", (M.String "cpu"))]))])));
  line ("DECODE machine.forward missing-port " ^ show_issues (T.decode (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu"))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Int (2)))]))])))
let sec_decode_15 () =
  line ("DECODE machine.unforward ok " ^ show_issues (T.decode (find "machine.unforward") (M.Object [("id", (M.String "fwd1"))])));
  line ("DECODE machine.unforward missing " ^ show_issues (T.decode (find "machine.unforward") (M.Object [])));
  line ("DECODE automation.create at-prompt " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "do it")); ("to", (M.Object [("session", (M.String "ses_9"))]))])); ("expires", (M.String "2027")); ("timeout", (M.String "5m"))])));
  line ("DECODE automation.create every-sub " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "every")); ("every", (M.String "1h"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "go")); ("to", (M.Object [("subagent", (M.String "explore")); ("model", (M.String "openai/gpt-5#fast"))]))]))])));
  line ("DECODE automation.create cron-code " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "cron")); ("cron", (M.String "0 * * * *"))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])));
  line ("DECODE automation.create event-shell " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "event")); ("server", (M.String "srv")); ("event", (M.String "push")); ("args", (M.Object [("x", (M.Int (1)))]))])); ("action", (M.Object [("type", (M.String "shell")); ("command", (M.String "ls"))]))])))
let sec_decode_16 () =
  line ("DECODE automation.create missing-all " ^ show_issues (T.decode (find "automation.create") (M.Object [])));
  line ("DECODE automation.create empty-name " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])));
  line ("DECODE automation.create trig-bad-type " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "when"))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])));
  line ("DECODE automation.create trig-no-type " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("at", (M.String "x"))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])));
  line ("DECODE automation.create trig-str " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.String "at")); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])));
  line ("DECODE automation.create trig-at-missing " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("tz", (M.Int (1)))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])))
let sec_decode_17 () =
  line ("DECODE automation.create event-empty " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "event")); ("server", (M.String "")); ("event", (M.String ""))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])));
  line ("DECODE automation.create event-args-arr " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "event")); ("server", (M.String "s")); ("event", (M.String "e")); ("args", (M.Array []))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))]))])));
  line ("DECODE automation.create act-bad " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "dance"))]))])));
  line ("DECODE automation.create act-no-type " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object []))])));
  line ("DECODE automation.create act-empty-prompt " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String ""))]))])));
  line ("DECODE automation.create target-both " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("session", (M.String "ses_1")); ("subagent", (M.String "a"))]))]))])))
let sec_decode_18 () =
  line ("DECODE automation.create target-empty " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object []))]))])));
  line ("DECODE automation.create target-model-only " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("model", (M.String "p/m"))]))]))])));
  line ("DECODE automation.create target-ses-bad " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("session", (M.String "nope"))]))]))])));
  line ("DECODE automation.create model-bad1 " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("subagent", (M.String "a")); ("model", (M.String "noslash"))]))]))])));
  line ("DECODE automation.create model-bad2 " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("subagent", (M.String "a")); ("model", (M.String "/m"))]))]))])));
  line ("DECODE automation.create model-bad3 " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("subagent", (M.String "a")); ("model", (M.String "p/#v"))]))]))])))
let sec_decode_19 () =
  line ("DECODE automation.create model-bad4 " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("subagent", (M.String "a")); ("model", (M.String "p/m#"))]))]))])));
  line ("DECODE automation.create model-bad5 " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("subagent", (M.String "a")); ("model", (M.String "p#x/m"))]))]))])));
  line ("DECODE automation.create model-ok2 " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "prompt")); ("prompt", (M.String "x")); ("to", (M.Object [("subagent", (M.String "a")); ("model", (M.String "p/m"))]))]))])));
  line ("DECODE automation.create expires-num " ^ show_issues (T.decode (find "automation.create") (M.Object [("name", (M.String "n")); ("trigger", (M.Object [("type", (M.String "at")); ("at", (M.String "2026-01-01T00:00:00Z")); ("tz", (M.String "UTC"))])); ("action", (M.Object [("type", (M.String "code")); ("code", (M.String "tools.x()"))])); ("expires", (M.Int (3)))])));
  line ("DECODE automation.update ok " ^ show_issues (T.decode (find "automation.update") (M.Object [("id", (M.String "aut_1")); ("name", (M.String "n2")); ("expires", (M.Bool false)); ("timeout", (M.String "1h"))])));
  line ("DECODE automation.update expires-true " ^ show_issues (T.decode (find "automation.update") (M.Object [("id", (M.String "aut_1")); ("expires", (M.Bool true))])))
let sec_decode_20 () =
  line ("DECODE automation.update timeout-num " ^ show_issues (T.decode (find "automation.update") (M.Object [("id", (M.String "aut_1")); ("timeout", (M.Int (3)))])));
  line ("DECODE automation.update id-bad " ^ show_issues (T.decode (find "automation.update") (M.Object [("id", (M.String "x1"))])));
  line ("DECODE automation.update missing-id " ^ show_issues (T.decode (find "automation.update") (M.Object [])));
  line ("DECODE automation.update trig-act " ^ show_issues (T.decode (find "automation.update") (M.Object [("id", (M.String "aut_1")); ("trigger", (M.Object [("type", (M.String "cron")); ("cron", (M.String "0 * * * *"))])); ("action", (M.Object [("type", (M.String "shell")); ("command", (M.String "ls"))]))])));
  line ("DECODE automation.pause ok " ^ show_issues (T.decode (find "automation.pause") (M.Object [("id", (M.String "aut_1"))])));
  line ("DECODE automation.resume bad " ^ show_issues (T.decode (find "automation.resume") (M.Object [("id", (M.String "no"))])))
let sec_decode_21 () =
  line ("DECODE automation.delete missing " ^ show_issues (T.decode (find "automation.delete") (M.Object [])))
let sec_validate_0 () =
  line ("VALIDATE opencode.session.rename ok " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.session.rename") (M.Object [("title", (M.String "  New  "))])));
  line ("VALIDATE opencode.session.rename blank " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.session.rename") (M.Object [("title", (M.String " \xc2\xa0\xe3\x80\x80 "))])));
  line ("VALIDATE opencode.session.rename missing " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.session.rename") (M.Object [])));
  line ("VALIDATE opencode.artifact_create files " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.artifact_create") (M.Object [("files", (M.Object [("a", (M.String "1"))]))])));
  line ("VALIDATE opencode.artifact_create dir " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.artifact_create") (M.Object [("directory", (M.String "/d"))])));
  line ("VALIDATE opencode.artifact_create both " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.artifact_create") (M.Object [("files", (M.Object [])); ("directory", (M.String "/d"))])))
let sec_validate_1 () =
  line ("VALIDATE opencode.artifact_create neither " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.artifact_create") (M.Object [])));
  line ("VALIDATE opencode.artifact_create files-bad " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.artifact_create") (M.Object [("files", (M.Object [("a", (M.Int (1)))]))])));
  line ("VALIDATE opencode.artifact_create files-str " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.artifact_create") (M.Object [("files", (M.String "x")); ("directory", (M.String "/d"))])));
  line ("VALIDATE opencode.artifact_update dir-num " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.artifact_update") (M.Object [("directory", (M.Int (1)))])));
  line ("VALIDATE machine.copy ok " ^ show_result (T.validate ~session_id:"ses_me" (find "machine.copy") (M.Object [("from", (M.String "gpu:~/a")); ("to", (M.String "/tmp/b"))])));
  line ("VALIDATE machine.copy both-local " ^ show_result (T.validate ~session_id:"ses_me" (find "machine.copy") (M.Object [("from", (M.String "/a")); ("to", (M.String "/b"))])))
let sec_validate_2 () =
  line ("VALIDATE machine.move same " ^ show_result (T.validate ~session_id:"ses_me" (find "machine.move") (M.Object [("from", (M.String "gpu:/a")); ("to", (M.String "gpu:/b"))])));
  line ("VALIDATE machine.copy missing " ^ show_result (T.validate ~session_id:"ses_me" (find "machine.copy") (M.Object [("from", (M.String "gpu:/a"))])));
  line ("VALIDATE machine.copy num " ^ show_result (T.validate ~session_id:"ses_me" (find "machine.copy") (M.Object [("from", (M.Int (1))); ("to", (M.String "gpu:/b"))])));
  line ("VALIDATE opencode.session.interrupt self " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.session.interrupt") (M.Object [("sessionID", (M.String "ses_me"))])));
  line ("VALIDATE opencode.session.interrupt other " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.session.interrupt") (M.Object [("sessionID", (M.String "ses_you"))])));
  line ("VALIDATE opencode.session.interrupt missing " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.session.interrupt") (M.Object [])))
let sec_validate_3 () =
  line ("VALIDATE opencode.models any " ^ show_result (T.validate ~session_id:"ses_me" (find "opencode.models") (M.Object [("limit", (M.Int (0)))])));
  line ("VALIDATE automation.create any " ^ show_result (T.validate ~session_id:"ses_me" (find "automation.create") (M.Object [])))

let show_asrc = function
  | Ok `Files -> "files"
  | Ok (`Directory d) -> "dir:" ^ esc d
  | Error e -> "err:" ^ esc e

let sec_asrc_0 () =
  line ("ASRC 0 " ^ show_asrc (T.artifact_source (M.Object [("files", (M.Object [("a", (M.String "1"))]))])));
  line ("ASRC 1 " ^ show_asrc (T.artifact_source (M.Object [("directory", (M.String "/d"))])));
  line ("ASRC 2 " ^ show_asrc (T.artifact_source (M.Object [])));
  line ("ASRC 3 " ^ show_asrc (T.artifact_source (M.Object [("files", (M.Object [])); ("directory", (M.String "/d"))])));
  line ("ASRC 4 " ^ show_asrc (T.artifact_source (M.Object [("files", (M.Array []))])));
  line ("ASRC 5 " ^ show_asrc (T.artifact_source (M.String "x")))
let sec_asrc_1 () =
  line ("ASRC 6 " ^ show_asrc (T.artifact_source (M.Object [("files", (M.Object [("a", (M.Null))]))])));
  line ("ASRC 7 " ^ show_asrc (T.artifact_source (M.Object [("directory", (M.Int (1)))])));
  line ("RENAME 0 " ^ (match T.rename_title (M.Object [("title", (M.String "  Hi  "))]) with Ok v -> "ok:" ^ esc v | Error e -> "err:" ^ esc e));
  line ("RENAME 1 " ^ (match T.rename_title (M.Object [("title", (M.String ""))]) with Ok v -> "ok:" ^ esc v | Error e -> "err:" ^ esc e));
  line ("RENAME 2 " ^ (match T.rename_title (M.Object []) with Ok v -> "ok:" ^ esc v | Error e -> "err:" ^ esc e));
  line ("RENAME 3 " ^ (match T.rename_title (M.Object [("title", (M.Int (1)))]) with Ok v -> "ok:" ^ esc v | Error e -> "err:" ^ esc e))
let sec_asrc_2 () =
  line ("RENAME 4 " ^ (match T.rename_title (M.String "x") with Ok v -> "ok:" ^ esc v | Error e -> "err:" ^ esc e))

let set_home v = Unix.putenv "HOME" v
let host_cwd = function
  | "lexical" -> set_home "/home/tester"; "/work/proj"
  | "real" -> set_home (tmp ^ "/home"); tmp ^ "/proj/sub"
  | _ -> set_home (tmp ^ "/home"); tmp ^ "/proj"

let sec_perm_0 () =
  line ("PERM move-inside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "sub/dir"))])));
  line ("PERM move-cwd " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "."))])));
  line ("PERM move-abs-inside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "/work/proj/x"))])));
  line ("PERM move-outside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "/other/place"))])));
  line ("PERM move-parent " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "../sibling"))])));
  line ("PERM move-home " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "~/docs"))])))
let sec_perm_1 () =
  line ("PERM move-local-prefix " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "local:/etc"))])));
  line ("PERM move-machine " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.String "gpu:~/proj"))])));
  line ("PERM move-missing " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [])));
  line ("PERM move-num " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.move") (M.Object [("directory", (M.Int (1)))])));
  line ("PERM wt-remove-inside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.worktree_remove") (M.Object [("directory", (M.String "wt1"))])));
  line ("PERM wt-remove-outside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.worktree_remove") (M.Object [("directory", (M.String "/else/wt"))])))
let sec_perm_2 () =
  line ("PERM copy-local-machine " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "src.txt")); ("to", (M.String "gpu:~/dst.txt"))])));
  line ("PERM copy-machine-local " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "gpu:/data/a.bin")); ("to", (M.String "/tmp/b.bin"))])));
  line ("PERM copy-machine-machine " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "gpu:/a")); ("to", (M.String "cpu:/b"))])));
  line ("PERM copy-both-local " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "/a/x")); ("to", (M.String "rel/y"))])));
  line ("PERM copy-same-outside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "/outside/a")); ("to", (M.String "/outside/b"))])));
  line ("PERM move-outside-in " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.move") (M.Object [("from", (M.String "/outside/a.txt")); ("to", (M.String "in.txt"))])))
let sec_perm_3 () =
  line ("PERM copy-home " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "~/a.txt")); ("to", (M.String "gpu:~/b.txt"))])));
  line ("PERM copy-local-prefix " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "local:~/a")); ("to", (M.String "gpu:/b"))])));
  line ("PERM copy-missing " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.copy") (M.Object [("from", (M.String "gpu:/a"))])));
  line ("PERM forward-ok " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu")); ("port", (M.Int (8080)))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Float (9090.0)))]))])));
  line ("PERM forward-frac " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu")); ("port", (M.Float (80.9)))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Int (81)))]))])));
  line ("PERM forward-bad " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu"))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Int (81)))]))])))
let sec_perm_4 () =
  line ("PERM forward-str-port " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "machine.forward") (M.Object [("from", (M.Object [("machine", (M.String "gpu")); ("port", (M.String "80"))])); ("to", (M.Object [("machine", (M.String "cpu")); ("port", (M.Int (81)))]))])));
  line ("PERM artifact-dir-inside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.artifact_create") (M.Object [("directory", (M.String "site"))])));
  line ("PERM artifact-dir-outside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.artifact_update") (M.Object [("directory", (M.String "/srv/site"))])));
  line ("PERM artifact-files " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.artifact_create") (M.Object [("files", (M.Object [("a", (M.String "1"))]))])));
  line ("PERM rename-none " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.session.rename") (M.Object [("title", (M.String "x"))])));
  line ("PERM models-none " ^ show_requests (T.permission_requests ~cwd:(host_cwd "lexical") (find "opencode.models") (M.Object [])))
let sec_perm_5 () =
  line ("PERM move-real-sub " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "opencode.session.move") (M.Object [("directory", (M.String (tmp ^ "/proj/other")))])));
  line ("PERM move-real-outside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "opencode.session.move") (M.Object [("directory", (M.String (tmp ^ "/outside")))])));
  line ("PERM move-real-link " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "opencode.session.move") (M.Object [("directory", (M.String (tmp ^ "/proj/link")))])));
  line ("PERM move-real-rel-link " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "opencode.session.move") (M.Object [("directory", (M.String "../link"))])));
  line ("PERM copy-real-link-file " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "machine.copy") (M.Object [("from", (M.String (tmp ^ "/proj/link/secret.txt"))); ("to", (M.String "copy.txt"))])));
  line ("PERM copy-real-inside " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "machine.copy") (M.Object [("from", (M.String "../file.txt")); ("to", (M.String (tmp ^ "/outside/new.txt")))])))
let sec_perm_6 () =
  line ("PERM artifact-real-link " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "opencode.artifact_create") (M.Object [("directory", (M.String (tmp ^ "/proj/link")))])));
  line ("PERM move-real-home " ^ show_requests (T.permission_requests ~cwd:(host_cwd "real") (find "opencode.session.move") (M.Object [("directory", (M.String "~/docs"))])));
  line ("PERM move-proj-root " ^ show_requests (T.permission_requests ~cwd:(host_cwd "realproj") (find "opencode.session.move") (M.Object [("directory", (M.String "sub"))])));
  line ("PERM copy-proj-out " ^ show_requests (T.permission_requests ~cwd:(host_cwd "realproj") (find "machine.copy") (M.Object [("from", (M.String "file.txt")); ("to", (M.String (tmp ^ "/outside/x.txt")))])))
let sec_perm_target_0 () =
  line ("PTARGET lex-file-inside " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:false "a/b.txt"));
  line ("PTARGET lex-dir-inside " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:true "a/b"));
  line ("PTARGET lex-file-outside " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:false "/x/y.txt"));
  line ("PTARGET lex-dir-root " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:true "/"));
  line ("PTARGET lex-file-root " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:false "/f.txt"));
  line ("PTARGET lex-machine-file " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:false "gpu:~/a/b.txt"))
let sec_perm_target_1 () =
  line ("PTARGET lex-machine-dir " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:true "gpu:~/a/b"));
  line ("PTARGET lex-machine-rootfile " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:false "gpu:/f.txt"));
  line ("PTARGET lex-dotdot " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:false "a/../../x.txt"));
  line ("PTARGET lex-home-file " ^ show_target (T.perm_target ~cwd:(host_cwd "lexical") ~directory:false "~/a.txt"));
  line ("PTARGET real-link-file " ^ show_target (T.perm_target ~cwd:(host_cwd "real") ~directory:false (tmp ^ "/proj/link/secret.txt")));
  line ("PTARGET real-link-dir " ^ show_target (T.perm_target ~cwd:(host_cwd "real") ~directory:true (tmp ^ "/proj/link")))
let sec_perm_target_2 () =
  line ("PTARGET real-inside-file " ^ show_target (T.perm_target ~cwd:(host_cwd "real") ~directory:false "../file.txt"))
let sec_custom_0 () =
  line ("CUSTOM def1 " ^ show_def (T.def ~namespace:"a.b.c" ~name:"x" ~id:"i1" ~description:"d" ()));
  line ("CUSTOM def2 " ^ show_def (T.def ~namespace:"ns" ~name:"y" ~id:"i2" ~description:"d2" ~permission_action:"edit" ~idempotent:true ~pinned:true ~async_:true ~native:(M.Object [("k", M.Int 1)]) ()));
  line ("CUSTOM def3 " ^ show_def (T.def ~namespace:"ns" ~name:"z" ~id:"i3" ~description:"" ~async_:false ()));
  line ("JSONSTR 0 " ^ esc (T.json_string "plain"));
  line ("JSONSTR 1 " ^ esc (T.json_string "a\"b"));
  line ("JSONSTR 2 " ^ esc (T.json_string "a\\b"))
let sec_custom_1 () =
  line ("JSONSTR 3 " ^ esc (T.json_string "a\nb\tc\rd"));
  line ("JSONSTR 4 " ^ esc (T.json_string "\x01\x1f\x7f"));
  line ("JSONSTR 5 " ^ esc (T.json_string "\x08\x0c"));
  line ("JSONSTR 6 " ^ esc (T.json_string "caf\xc3\x83\xc2\xa9"));
  line ("JSONSTR 7 " ^ esc (T.json_string ""))
let () =
  sec_definitions ();
  sec_enabled ();
  sec_content_0 ();
  sec_content_1 ();
  sec_content_2 ();
  sec_content_3 ();
  sec_content_4 ();
  sec_content_5 ();
  sec_artdesc_0 ();
  sec_trim_0 ();
  sec_trim_1 ();
  sec_trim_2 ();
  sec_trim_3 ();
  sec_trim_4 ();
  sec_machine_0 ();
  sec_machine_1 ();
  sec_machine_2 ();
  sec_machine_3 ();
  sec_machine_4 ();
  sec_machine_5 ();
  sec_machine_6 ();
  sec_summary_0 ();
  sec_summary_1 ();
  sec_summary_2 ();
  sec_models_0 ();
  sec_models_1 ();
  sec_models_2 ();
  sec_models_out_0 ();
  sec_decode_0 ();
  sec_decode_1 ();
  sec_decode_2 ();
  sec_decode_3 ();
  sec_decode_4 ();
  sec_decode_5 ();
  sec_decode_6 ();
  sec_decode_7 ();
  sec_decode_8 ();
  sec_decode_9 ();
  sec_decode_10 ();
  sec_decode_11 ();
  sec_decode_12 ();
  sec_decode_13 ();
  sec_decode_14 ();
  sec_decode_15 ();
  sec_decode_16 ();
  sec_decode_17 ();
  sec_decode_18 ();
  sec_decode_19 ();
  sec_decode_20 ();
  sec_decode_21 ();
  sec_validate_0 ();
  sec_validate_1 ();
  sec_validate_2 ();
  sec_validate_3 ();
  sec_asrc_0 ();
  sec_asrc_1 ();
  sec_asrc_2 ();
  sec_perm_0 ();
  sec_perm_1 ();
  sec_perm_2 ();
  sec_perm_3 ();
  sec_perm_4 ();
  sec_perm_5 ();
  sec_perm_6 ();
  sec_perm_target_0 ();
  sec_perm_target_1 ();
  sec_perm_target_2 ();
  sec_custom_0 ();
  sec_custom_1 ();
