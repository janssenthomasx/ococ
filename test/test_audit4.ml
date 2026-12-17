open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let request method_ path =
  {
    Http_server.method_;
    path;
    query = [];
    headers = [];
    body = "";
  }

let () =
  (* GET /openapi.json serves the HttpApi document, not the web
     shell (verified against the original binary). *)
  let response =
    Http_server.handle ~handler:(fun _ _ _ -> None)
      (request "GET" "/openapi.json")
  in
  check "openapi status" (response.status = 200);
  check "openapi content type"
    (List.assoc_opt "content-type" response.headers
    = Some "application/json");
  (match Json.parse response.body with
   | Ok doc ->
       check "openapi version"
         (Json.find "openapi" doc = Some (Json.String "3.1.0"));
       (match Json.find "paths" doc with
        | Some (Json.Object paths) ->
            check "openapi paths nonempty" (List.length paths > 50);
            check "openapi session path"
              (List.mem_assoc "/api/session" paths)
        | _ -> failwith "openapi paths shape")
   | Error _ -> failwith "openapi body parses");
  (* keybind Definitions transcribed from config/keybind.ts. *)
  check "keybind count" (List.length Tui_keybind.definitions = 242);
  (match Tui_keybind.find "app.exit" with
   | Some definition ->
       check "app.exit default"
         (definition.default = "ctrl+c,ctrl+d,<leader>q")
   | None -> failwith "app.exit present");
  (match Tui_keybind.find "prompt.paste" with
   | Some definition -> check "prompt.paste default" (definition.default = "ctrl+v")
   | None -> failwith "prompt.paste present");
  let config =
    match
      Json.parse
        {|{"keybinds":{"leader":"ctrl+a","app.exit":"none","session.new":["<leader>n","ctrl+n"],"diff.open":false}}|}
    with
    | Ok value -> value
    | Error _ -> failwith "config parses"
  in
  let resolved = Tui_keybind.resolve config in
  check "leader override" (Tui_keybind.leader_of config = "ctrl+a");
  check "none override" (List.assoc_opt "app.exit" resolved = Some []);
  check "false override" (List.assoc_opt "diff.open" resolved = Some []);
  check "array override"
    (List.assoc_opt "session.new" resolved = Some [ "<leader>n"; "ctrl+n" ]);
  check "expand leader"
    (Tui_keybind.expand_leader ~leader:"ctrl+a" "<leader>n" = "ctrl+an");
  (* builtin themes cover the original asset names. *)
  let names = Tui_themes.all_names Tui_themes.empty_registry in
  List.iter
    (fun name ->
      check ("theme " ^ name) (List.mem name names))
    [
      "aura"; "ayu"; "catppuccin"; "dracula"; "github"; "gruvbox";
      "material"; "matrix"; "monokai"; "nord"; "one-dark"; "opencode";
      "solarized"; "tokyonight"; "system";
    ];
  print_endline "test_audit4 ok"
