(* Differential oracle for drive_manifest: drives the real
   lib/drive_manifest.ml. decode cases go through JSON texts
   (the real Json.parse path); resolve cases use temp files
   under $FIXDIR. The runner rewrites the $FIXDIR prefix. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bool_s b = if b then "true" else "false"
let line2 label value = Printf.printf "%s=%s\n" label value

let opt_str_dump = function
  | Some s -> "Some(" ^ esc s ^ ")"
  | None -> "None"

let manifest_dump (m : Drive_manifest.t) =
  Printf.sprintf "ui=%s,backend=%s,viewport=%s,timeline=%s" (esc m.ui)
    (esc m.backend)
    (match m.viewport with
     | Some (cols, rows) -> Printf.sprintf "(%d,%d)" cols rows
     | None -> "None")
    (opt_str_dump m.timeline)

let error_dump (e : Drive_manifest.error) =
  Printf.sprintf "reason=%s,path=%s,message=%s" (esc e.reason)
    (opt_str_dump e.path) (esc e.message)

let resolve_dump = function
  | Ok m -> "Ok(" ^ manifest_dump m ^ ")"
  | Error e -> "Error(" ^ error_dump e ^ ")"

let decode_dump = function
  | Ok m -> "Ok(" ^ manifest_dump m ^ ")"
  | Error msg -> "Error(" ^ esc msg ^ ")"

let fixdir = Sys.getenv "FIXDIR"

let write_file path contents =
  let oc = open_out_bin path in
  output_string oc contents;
  close_out oc

let resolve_case label env file_setup =
  (match file_setup with
   | `None -> ()
   | `Contents (name, contents) -> write_file (Filename.concat fixdir name) contents
   | `Directory name ->
       let path = Filename.concat fixdir name in
       if not (Sys.file_exists path) then Unix.mkdir path 0o755);
  let getenv name = List.assoc_opt name env in
  line2 label (resolve_dump (Drive_manifest.resolve ~getenv ()))

let () =
  let name_case label name = line2 label (bool_s (Drive_manifest.valid_name name)) in
  name_case "name_empty" "";
  name_case "name_one" "1";
  name_case "name_simple" "inst-1.x_y";
  name_case "name_dash_first" "-x";
  name_case "name_dot_first" ".x";
  name_case "name_slash" "a/b";
  name_case "name_space" "a b";
  name_case "name_64" (String.make 64 'a');
  name_case "name_65" (String.make 65 'a');
  name_case "name_upper" "AbC9";
  let endpoint_case label v =
    line2 label (bool_s (Drive_manifest.valid_endpoint v))
  in
  endpoint_case "ep_ok" "ws://127.0.0.1:40900";
  endpoint_case "ep_path" "ws://127.0.0.1:40900/ui";
  endpoint_case "ep_port0" "ws://127.0.0.1:0";
  endpoint_case "ep_no_port" "ws://127.0.0.1:";
  endpoint_case "ep_slash_only" "ws://127.0.0.1:/x";
  endpoint_case "ep_leading_zero" "ws://127.0.0.1:080";
  endpoint_case "ep_plus" "ws://127.0.0.1:+80";
  endpoint_case "ep_host" "ws://localhost:80";
  endpoint_case "ep_wss" "wss://127.0.0.1:80";
  endpoint_case "ep_max" "ws://127.0.0.1:4611686018427387903";
  endpoint_case "ep_over" "ws://127.0.0.1:4611686018427387904";
  endpoint_case "ep_huge" "ws://127.0.0.1:99999999999999999999999";
  endpoint_case "ep_alpha" "ws://127.0.0.1:80a";
  endpoint_case "ep_empty" "";
  endpoint_case "ep_prefix_only" "ws://127.0.0.1:";
  let decode_case label text =
    line2 label (decode_dump (Drive_manifest.decode text))
  in
  let ep = {|"endpoints":{"ui":"ws://127.0.0.1:1","backend":"ws://127.0.0.1:2"}|} in
  decode_case "dec_full"
    {|{"endpoints":{"ui":"ws://127.0.0.1:40900","backend":"ws://127.0.0.1:40950"},"viewport":{"cols":120,"rows":40},"recording":{"timeline":"/tmp/timeline.jsonl"}}|};
  decode_case "dec_minimal" ("{" ^ ep ^ "}");
  decode_case "dec_no_endpoints" "{}";
  decode_case "dec_ui_missing" {|{"endpoints":{"backend":"ws://127.0.0.1:2"}}|};
  decode_case "dec_ui_number" {|{"endpoints":{"ui":3,"backend":"ws://127.0.0.1:2"}}|};
  decode_case "dec_ui_bad" {|{"endpoints":{"ui":"http://127.0.0.1:1","backend":"ws://127.0.0.1:2"}}|};
  decode_case "dec_nonobj" "[]";
  decode_case "dec_endpoints_nonobj" {|{"endpoints":"x"}|};
  let vp cols rows =
    "{" ^ ep ^ {|,"viewport":{"cols":|} ^ cols ^ {|,"rows":|} ^ rows ^ "}}"
  in
  decode_case "dec_vp_ok" (vp "120" "40");
  decode_case "dec_vp_zero" (vp "0" "40");
  decode_case "dec_vp_neg" (vp "-3" "40");
  decode_case "dec_vp_float" (vp "5.0" "40");
  decode_case "dec_vp_exp" (vp "5e2" "40");
  decode_case "dec_vp_big" (vp "4611686018427387903" "1");
  decode_case "dec_vp_over" (vp "4611686018427387904" "1");
  decode_case "dec_vp_string" ("{" ^ ep ^ {|,"viewport":{"cols":"120","rows":40}}|});
  decode_case "dec_vp_nonobj" ("{" ^ ep ^ {|,"viewport":3}|});
  decode_case "dec_tl_relative" ("{" ^ ep ^ {|,"recording":{"timeline":"relative/path"}}|});
  decode_case "dec_tl_empty" ("{" ^ ep ^ {|,"recording":{"timeline":""}}|});
  decode_case "dec_tl_missing" ("{" ^ ep ^ {|,"recording":{}}|});
  decode_case "dec_tl_number" ("{" ^ ep ^ {|,"recording":{"timeline":3}}|});
  decode_case "dec_both_bad"
    ("{" ^ ep ^ {|,"viewport":{"cols":0,"rows":40},"recording":{"timeline":"relative"}}|});
  let reg = [ ("DRIVE_REGISTRY_DIR", fixdir) ] in
  resolve_case "res_unset" [] `None;
  resolve_case "res_one" [ ("OPENCODE_DRIVE", "1") ] `None;
  resolve_case "res_invalid" [ ("OPENCODE_DRIVE", "-bad") ] `None;
  resolve_case "res_notfound" (("OPENCODE_DRIVE", "inst1") :: reg) `None;
  resolve_case "res_readerr" (("OPENCODE_DRIVE", "inst2") :: reg) (`Directory "inst2.json");
  resolve_case "res_good" (("OPENCODE_DRIVE", "inst1") :: reg)
    (`Contents
       ( "inst1.json",
         {|{"endpoints":{"ui":"ws://127.0.0.1:40900","backend":"ws://127.0.0.1:40950"},"viewport":{"cols":120,"rows":40},"recording":{"timeline":"/tmp/timeline.jsonl"}}|} ));
  resolve_case "res_bad_schema" (("OPENCODE_DRIVE", "inst1") :: reg)
    (`Contents
       ( "inst1.json",
         {|{"endpoints":{"ui":"http://x","backend":"ws://127.0.0.1:2"}}|} ));
  resolve_case "res_xdg"
    [ ("OPENCODE_DRIVE", "inst1"); ("XDG_STATE_HOME", fixdir ^ "/state") ]
    `None;
  resolve_case "res_home"
    [ ("OPENCODE_DRIVE", "inst1"); ("HOME", fixdir ^ "/home") ]
    `None;
  resolve_case "res_nohome" [ ("OPENCODE_DRIVE", "inst1") ] `None;
  resolve_case "res_reg_empty"
    [ ("OPENCODE_DRIVE", "inst1"); ("DRIVE_REGISTRY_DIR", "") ]
    `None;
  resolve_case "res_good_minimal" (("OPENCODE_DRIVE", "a.b-c_d") :: reg)
    (`Contents
       ( "a.b-c_d.json",
         {|{"endpoints":{"ui":"ws://127.0.0.1:9","backend":"ws://127.0.0.1:10"}}|} ))
