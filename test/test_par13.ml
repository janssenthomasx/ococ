open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let json text =
  match Json.parse text with Ok value -> value | Error _ -> assert false

let () =
  (* migrateMcp: legacy enabled becomes disabled (negated), enabled
     dropped. Verified against the original /api/config output. *)
  let normalized, _ =
    Config_load.normalize_legacy
      (json
         {|{"mcp":{"bogus":{"type":"local","command":["x"],"enabled":true},"off":{"type":"remote","url":"https://example.com","enabled":false}}}|})
  in
  let servers =
    match Json.find "mcp" normalized with
    | Some mcp -> Json.find "servers" mcp
    | None -> None
  in
  let field server name =
    match servers with
    | Some servers -> (
        match Json.find server servers with
        | Some entry -> Json.find name entry
        | None -> None)
    | None -> None
  in
  check "enabled true -> disabled false"
    (field "bogus" "disabled" = Some (Json.Bool false));
  check "enabled dropped" (field "bogus" "enabled" = None);
  check "enabled false -> disabled true"
    (field "off" "disabled" = Some (Json.Bool true));
  print_endline "test_par13 ok"
