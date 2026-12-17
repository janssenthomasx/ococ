open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("provider8: " ^ name)

let () =
  (* MCP _meta async/native read through into both definition
     shapes (ToolDefinition.async/native). *)
  let tool : Mcp.tool =
    {
      server = "srv";
      name = "search";
      title = None;
      description = Some "Search";
      input_schema = Json.Object [];
      output_schema = None;
      annotations = None;
      meta =
        Some
          (Json.Object
             [
               ("async", Json.Bool true);
               ( "native",
                 Json.Object
                   [ ("openai", Json.Object [ ("type", Json.String "web_search") ]) ]
               );
             ]);
      codemode = true;
    }
  in
  check "mcp meta async" (Mcp_wiring.meta_async tool = Some true);
  check "mcp meta native" (Mcp_wiring.meta_native tool <> None);
  let plain = { tool with meta = None } in
  check "mcp plain async" (Mcp_wiring.meta_async plain = None);
  check "mcp plain native" (Mcp_wiring.meta_native plain = None);
  (* Fork epoch seeding: parent state + entries copied; epoch at
     or before copied seq kept, after copied seq rebased. *)
  let dir = Filename.temp_file "provider8" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let db_path = Filename.concat dir "opencode.db" in
  let store = match Sqlite_store.open_store db_path with Ok store -> store | Error _ -> failwith "open_store" in
  ignore (Sqlite_store.exec store "PRAGMA foreign_keys=OFF;");
  Sqlite_store.instruction_values_save store "ses_parent"
    [ ("core/codemode", Json.String "catalog-v1") ];
  ignore
    (Sqlite_store.instruction_entry_put store "ses_parent" "core/codemode"
       (Some (Json.String "catalog-v1")));
  Sqlite_store.instruction_advance_epoch store "ses_parent" 3;
  Sqlite_store.instruction_fork_seed store ~parent_id:"ses_parent"
    ~child_id:"ses_child" ~copied_seq:5;
  check "fork epoch kept"
    (Sqlite_store.instruction_epoch_start store "ses_child" = Some 3);
  check "fork values copied"
    (Sqlite_store.instruction_values_load store "ses_child"
     = [ ("core/codemode", Json.String "catalog-v1") ]);
  (match Sqlite_store.instruction_entries store "ses_child" with
   | Ok [ ("core/codemode", Json.String "catalog-v1") ] -> ()
   | _ -> check "fork entries copied" false);
  (* Epoch after the copied history: fresh baseline at copied+1. *)
  Sqlite_store.instruction_fork_seed store ~parent_id:"ses_parent"
    ~child_id:"ses_child2" ~copied_seq:1;
  check "fork epoch rebased"
    (Sqlite_store.instruction_epoch_start store "ses_child2" = Some 2);
  (* No parent state: nothing seeded. *)
  Sqlite_store.instruction_fork_seed store ~parent_id:"ses_none"
    ~child_id:"ses_child3" ~copied_seq:0;
  check "fork no state"
    (Sqlite_store.instruction_epoch_start store "ses_child3" = None);
  print_endline "test_provider8 ok"
