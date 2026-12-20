(* Oracle: drives the real lib/release.ml (+ lib/json.ml).
   Canonical lines must match release_harness.sla exactly. *)

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let line label body = Printf.printf "%s%s\n" label (esc body)
let boolean b = if b then "true" else "false"
let opt_str = function Some s -> s | None -> "-"
let result_str = function Ok s -> "ok:" ^ s | Error e -> "err:" ^ e
let list_str items = "[" ^ String.concat "," items ^ "]"
let pairs_str items =
  "[" ^ String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) items) ^ "]"

let () =
  line "channel env="
    (Release.channel_of ~env_channel:(Some "beta") ~env_version:(Some "1.2.3")
       ~branch:"main");
  line "channel env-empty-version="
    (Release.channel_of ~env_channel:(Some "") ~env_version:(Some "1.2.3")
       ~branch:"main");
  line "channel version-latest="
    (Release.channel_of ~env_channel:None ~env_version:(Some "2.0.0")
       ~branch:"feat/x");
  line "channel preview-version-branch="
    (Release.channel_of ~env_channel:None
       ~env_version:(Some "0.0.0-beta-1") ~branch:"feat/x y");
  line "channel branch-sanitize="
    (Release.channel_of ~env_channel:None ~env_version:None
       ~branch:"  Feature/Cool Thing! ");
  line "channel branch-dash="
    (Release.channel_of ~env_channel:None ~env_version:None ~branch:"-foo");
  line "channel branch-detached="
    (Release.channel_of ~env_channel:None ~env_version:None ~branch:"");
  line "channel branch-spaces="
    (Release.channel_of ~env_channel:None ~env_version:(Some "") ~branch:"   ");
  line "channel branch-bang="
    (Release.channel_of ~env_channel:None ~env_version:None ~branch:"!!!");
  line "preview latest=" (boolean (Release.is_preview "latest"));
  line "preview beta=" (boolean (Release.is_preview "beta"));
  line "sanitize=" (Release.sanitize_channel "a/b c.d_e-f~g");
  line "build run="
    (Release.preview_build_number ~run_number:(Some "42")
       ~run_attempt:(Some "1") ~now_iso:"2026-12-20T21:32:00Z");
  line "build run-attempt="
    (Release.preview_build_number ~run_number:(Some "42")
       ~run_attempt:(Some "3") ~now_iso:"2026-12-20T21:32:00Z");
  line "build run-attempt-empty="
    (Release.preview_build_number ~run_number:(Some "42") ~run_attempt:(Some "")
       ~now_iso:"2026-12-20T21:32:00Z");
  line "build iso="
    (Release.preview_build_number ~run_number:None ~run_attempt:None
       ~now_iso:"2026-12-20T21:32:00Z");
  line "build iso-short="
    (Release.preview_build_number ~run_number:(Some "") ~run_attempt:None
       ~now_iso:"2026-12");
  line "version env="
    (result_str
       (Release.version_of ~env_version:(Some "1.2.3") ~channel:"latest"
          ~build_number:"9"));
  line "version latest-err="
    (result_str
       (Release.version_of ~env_version:None ~channel:"latest"
          ~build_number:"9"));
  line "version preview="
    (result_str
       (Release.version_of ~env_version:(Some "") ~channel:"beta"
          ~build_number:"202612202132"));
  let input_str = function
    | Some (Release.Bump s) -> "bump:" ^ s
    | Some (Release.Explicit s) -> "explicit:" ^ s
    | None -> "-"
  in
  List.iter
    (fun (label, input) ->
      line label (input_str (Release.release_input_of input)))
    [
      ("input major=", "major");
      ("input minor=", "minor");
      ("input patch=", "patch");
      ("input semver=", "1.2.3");
      ("input semver-pre=", "1.2.3-beta.1");
      ("input semver-dot=", "1.2.3.beta");
      ("input semver-dotdash=", "1.2.3.beta-2");
      ("input short=", "1.2");
      ("input dash-empty=", "1.2.3-");
      ("input leading-zero=", "01.2.3");
      ("input alpha=", "1.2.x");
      ("input v-prefix=", "v1.2.3");
      ("input trailing-dot=", "1.2.3.");
      ("input empty=", "");
      ("input plus=", "1.2.3+build");
    ];
  line "encode=" (Release.encode_uri_component "a b/c~d!e*f'g(h)i");
  line "encode utf8=" (Release.encode_uri_component "café");
  line "encode empty=" (Release.encode_uri_component "");
  line "update npm="
    (Release.update_url ~channel:"beta" ~artifact:"cli" ~current:"1.2.3"
       ~brew:false ~brew_core:false);
  line "update brew="
    (Release.update_url ~channel:"feat/x" ~artifact:"cli" ~current:"1.2.3"
       ~brew:true ~brew_core:false);
  line "update brew-core="
    (Release.update_url ~channel:"beta" ~artifact:"cli" ~current:"1.2.3"
       ~brew:true ~brew_core:true);
  line "update encode="
    (Release.update_url ~channel:"a b" ~artifact:"c/d" ~current:"1 2"
       ~brew:false ~brew_core:false);
  line "latest-url=" Release.latest_metadata_url;
  List.iter
    (fun (label, s) -> line label (Release.os_of_uname s))
    [
      ("os darwin=", "Darwin");
      ("os linux=", "Linux");
      ("os mingw=", "MINGW64_NT-10.0");
      ("os msys=", "MSYS_NT-10.0");
      ("os cygwin=", "CYGWIN_NT-10.0");
      ("os freebsd=", "FreeBSD");
    ];
  List.iter
    (fun (label, s) -> line label (Release.arch_of_uname s))
    [
      ("arch aarch64=", "aarch64");
      ("arch x86_64=", "x86_64");
      ("arch arm64=", "arm64");
    ];
  line "combos=" (list_str Release.supported_combos);
  let probe uname_s uname_m : Release.probe =
    {
      uname_s;
      uname_m;
      rosetta = false;
      processor_identifier = "";
      avx2 = true;
      cpu_flags = "";
      darwin_avx1 = None;
      alpine = false;
      ldd_musl = false;
    }
  in
  let target_str = function
    | Release.Target s -> "target:" ^ s
    | Release.Unsupported s -> "unsupported:" ^ s
    | Release.Unsupported_cpu s -> "cpu:" ^ s
  in
  let target label p = line label (target_str (Release.target_of_probe p)) in
  target "target linux-x64=" (probe "Linux" "x86_64");
  target "target linux-baseline="
    { (probe "Linux" "x86_64") with avx2 = false };
  target "target linux-baseline-musl="
    { (probe "Linux" "x86_64") with avx2 = false; alpine = true };
  target "target linux-arm64-musl="
    { (probe "Linux" "aarch64") with ldd_musl = true };
  target "target darwin-arm64=" (probe "Darwin" "arm64");
  target "target darwin-rosetta="
    { (probe "Darwin" "x86_64") with rosetta = true };
  target "target darwin-no-avx="
    { (probe "Darwin" "x86_64") with darwin_avx1 = Some "0" };
  target "target darwin-baseline="
    { (probe "Darwin" "x86_64") with darwin_avx1 = Some "1"; avx2 = false };
  target "target linux-no-popcnt="
    { (probe "Linux" "x86_64") with cpu_flags = "fpu sse4_2 avx" };
  target "target linux-flags-ok="
    { (probe "Linux" "x86_64") with cpu_flags = "fpu sse4_2 popcnt avx2" };
  target "target windows-x64=" (probe "MINGW64_NT-10.0" "x86_64");
  target "target windows-arm64-suffix=" (probe "MINGW64_NT-10.0-ARM64" "x86_64");
  target "target windows-arm64-proc="
    {
      (probe "MSYS_NT-10.0" "x86_64") with
      processor_identifier = "ARMv8 (64-bit) Family 8";
    };
  target "target unsupported=" (probe "FreeBSD" "amd64");
  line "missing arm="
    (opt_str
       (Release.missing_cpu ~os:"linux" ~arch:"arm64" (probe "Linux" "aarch64")));
  let registry_str (registry, warning) = registry ^ "|" ^ opt_str warning in
  List.iter
    (fun (label, configured) ->
      line label (registry_str (Release.resolve_npm_registry configured)))
    [
      ("registry none=", None);
      ("registry https=", Some "https://npm.example.com/");
      ("registry http-slashes=", Some "http://localhost:4873///");
      ("registry empty=", Some "");
      ("registry slashes=", Some "///");
      ("registry invalid=", Some "ftp://example.com/");
    ];
  line "default-registry=" Release.default_npm_registry;
  let metadata_str = function
    | Some (version, scope) -> version ^ "|" ^ scope
    | None -> "-"
  in
  List.iter
    (fun (label, text) ->
      line label (metadata_str (Release.parse_latest_metadata text)))
    [
      ( "metadata ok=",
        "{\"version\":\"1.2.3\",\"package\":\"@opencode/cli\"}" );
      ( "metadata no-cli=",
        "{\"version\":\"1.2.3\",\"package\":\"opencode\"}" );
      ("metadata missing=", "{\"version\":\"1.2.3\"}");
      ( "metadata empty-version=",
        "{\"version\":\"\",\"package\":\"@opencode/cli\"}" );
      ( "metadata spaces=",
        "{\"version\": \"1.2.3\",\"package\": \"@opencode/cli\"}" );
      ( "metadata unterminated=",
        "{\"version\":\"1.2.3,\"package\":\"@opencode/cli\"}" );
    ];
  line "package=" (Release.package_name ~scope:"@opencode" ~target:"linux-x64");
  line "legacy-package=" (Release.legacy_package_name ~target:"linux-x64");
  line "tarball="
    (Release.tarball_filename ~target:"linux-x64" ~version:"1.2.3");
  line "tarball-url="
    (Release.tarball_url ~registry:"https://registry.npmjs.org"
       ~package_name:"@opencode/cli-linux-x64" ~target:"linux-x64"
       ~version:"1.2.3");
  line "probe-url="
    (Release.registry_probe_url ~registry:"https://registry.npmjs.org"
       ~package_name:"@opencode/cli-linux-x64" ~version:"1.2.3");
  line "probe-url-noslash="
    (Release.registry_probe_url ~registry:"https://r.example"
       ~package_name:"opencode" ~version:"1.2.3");
  line "probe-url-twoslash="
    (Release.registry_probe_url ~registry:"https://r.example"
       ~package_name:"a/b/c" ~version:"1.2.3");
  line "unavailable="
    (Release.version_unavailable_message ~version:"9.9.9" ~target:"linux-x64"
       ~package_name:"@opencode/cli-linux-x64");
  let binaries =
    [
      ("@opencode/cli-linux-x64", "1.2.3");
      ("@opencode/cli-darwin-arm64", "1.2.3");
    ]
  in
  line "wrapper="
    (Json.to_string
       (Release.wrapper_package_json ~name:"@opencode/cli" ~command:"opencode"
          ~legacy_command:(Some "opencode2") ~binary:"opencode"
          ~version:"1.2.3" ~license:"MIT" ~binaries));
  line "wrapper-source="
    (Json.to_string
       (Release.wrapper_package_json ~name:"@opencode/cli" ~command:"opencode"
          ~legacy_command:None ~binary:"opencode2" ~version:"1.2.3"
          ~license:"MIT" ~binaries:[]));
  line "binary linux="
    (Json.to_string
       (Release.binary_package_json ~target:"linux-x64" ~version:"1.2.3"
          ~license:"MIT"));
  line "binary windows="
    (Json.to_string
       (Release.binary_package_json ~target:"windows-x64-baseline"
          ~version:"1.2.3" ~license:"MIT"));
  line "pack-tarball="
    (Release.pack_tarball_name ~name:"@opencode/cli-linux-x64" ~version:"1.2.3");
  line "pack-tarball-plain="
    (Release.pack_tarball_name ~name:"opencode" ~version:"1.2.3");
  line "archive linux="
    (Release.archive_filename ~binary:"opencode" ~target:"linux-x64-musl");
  line "archive darwin="
    (Release.archive_filename ~binary:"opencode" ~target:"darwin-arm64");
  line "archives main-linux="
    (boolean
       (Release.archives_target ~node_distribution:false ~target:"linux-x64"));
  line "archives main-darwin="
    (boolean
       (Release.archives_target ~node_distribution:false ~target:"darwin-arm64"));
  line "archives node-darwin="
    (boolean
       (Release.archives_target ~node_distribution:true ~target:"darwin-arm64"));
  line "node-targets=" (list_str Release.node_targets);
  line "check empty="
    (result_str
       (Release.check_binary_versions ~name:"cli" ~expected:"1.2.3" []));
  line "check ok="
    (result_str
       (Release.check_binary_versions ~name:"cli" ~expected:"1.2.3" binaries));
  line "check mismatch="
    (result_str
       (Release.check_binary_versions ~name:"cli" ~expected:"9.9.9" binaries));
  line "check mixed="
    (result_str
       (Release.check_binary_versions ~name:"cli" ~expected:"1.2.3"
          [ ("a", "1.2.3"); ("b", "1.2.4"); ("c", "1.2.3") ]));
  line "install-dir=" (Release.install_dir "/home/u");
  line "binary-name linux=" (Release.installed_binary_name ~os:"linux");
  line "binary-name windows=" (Release.installed_binary_name ~os:"windows");
  line "shim-name linux=" (Release.legacy_shim_name ~os:"linux");
  line "shim-name windows=" (Release.legacy_shim_name ~os:"windows");
  line "shim linux=" (Release.legacy_shim_content ~os:"linux");
  line "shim windows=" (Release.legacy_shim_content ~os:"windows");
  let shell label ~zdotdir shell_name =
    line label
      (list_str
         (Release.shell_config_files ~home:"/home/u"
            ~xdg_config_home:"/xdg" ~zdotdir ~shell:shell_name))
  in
  line "shell fish="
    (list_str
       (Release.shell_config_files ~home:"/home/u"
          ~xdg_config_home:"/home/u/.config" ~zdotdir:None ~shell:"fish"));
  shell "shell zsh=" ~zdotdir:None "zsh";
  shell "shell zsh-zdotdir=" ~zdotdir:(Some "/zd") "zsh";
  shell "shell bash=" ~zdotdir:None "bash";
  shell "shell ash=" ~zdotdir:None "ash";
  shell "shell unknown=" ~zdotdir:None "tcsh";
  line "new-config zsh="
    (opt_str (Release.new_config_file ~home:"/home/u" ~zdotdir:None ~shell:"zsh"));
  line "new-config zsh-zdotdir="
    (opt_str
       (Release.new_config_file ~home:"/home/u" ~zdotdir:(Some "/zd")
          ~shell:"zsh"));
  line "new-config fish="
    (opt_str
       (Release.new_config_file ~home:"/home/u" ~zdotdir:None ~shell:"fish"));
  line "new-config bash="
    (opt_str
       (Release.new_config_file ~home:"/home/u" ~zdotdir:None ~shell:"bash"));
  line "path fish="
    (opt_str
       (Release.path_command ~shell:"fish" ~install_dir:"/home/u/.opencode/bin"));
  line "path zsh="
    (opt_str
       (Release.path_command ~shell:"zsh" ~install_dir:"/home/u/.opencode/bin"));
  line "path unknown="
    (opt_str
       (Release.path_command ~shell:"tcsh" ~install_dir:"/home/u/.opencode/bin"));
  let target_names items =
    list_str
      (List.map (Release.build_target_name ~binary:"opencode") items)
  in
  line "all-targets=" (target_names Release.all_build_targets);
  line "suffixes="
    (list_str (List.map Release.build_target_suffix Release.all_build_targets));
  line "bun-targets="
    (list_str (List.map Release.bun_compile_target Release.all_build_targets));
  let select_str = function
    | Ok items -> "ok:" ^ target_names items
    | Error e -> "err:" ^ e
  in
  let select label ~requested ~single ~baseline_flag ~host_os ~host_arch =
    line label
      (select_str
         (Release.select_build_targets ~requested ~single ~baseline_flag
            ~host_os ~host_arch))
  in
  select "select requested=" ~requested:(Some "linux-x64-musl") ~single:false
    ~baseline_flag:false ~host_os:"linux" ~host_arch:"x64";
  select "select unknown=" ~requested:(Some "plan9-x64") ~single:false
    ~baseline_flag:false ~host_os:"linux" ~host_arch:"x64";
  select "select all=" ~requested:None ~single:false ~baseline_flag:false
    ~host_os:"linux" ~host_arch:"x64";
  select "select single=" ~requested:None ~single:true ~baseline_flag:false
    ~host_os:"linux" ~host_arch:"x64";
  select "select single-baseline=" ~requested:None ~single:true
    ~baseline_flag:true ~host_os:"linux" ~host_arch:"x64";
  select "select single-arm=" ~requested:None ~single:true ~baseline_flag:false
    ~host_os:"darwin" ~host_arch:"arm64";
  select "select single-win=" ~requested:None ~single:true ~baseline_flag:true
    ~host_os:"win32" ~host_arch:"x64";
  line "triples="
    (list_str (List.map Release.cross_triple Release.all_build_targets));
  line "triple other="
    (Release.cross_triple
       { Release.os = "plan9"; arch = "x64"; musl = false; baseline = false });
  line "parcel="
    (list_str
       (List.map Release.parcel_watcher_package Release.all_build_targets));
  line "iroh="
    (list_str
       (List.map
          (fun t -> opt_str (Release.iroh_binding_package t))
          Release.all_build_targets));
  let opt_num = function Some n -> string_of_int n | None -> "-" in
  List.iter
    (fun (label, bytes, length) ->
      line label (opt_num (Release.progress_percent ~bytes ~length)))
    [
      ("percent 0=", 0, 100);
      ("percent 50=", 1, 2);
      ("percent over=", 300, 100);
      ("percent unknown=", 10, 0);
      ("percent negative-length=", 10, -5);
    ];
  List.iter
    (fun (label, bytes, length) ->
      line label (opt_str (Release.progress_bar ~bytes ~length)))
    [
      ("bar 0=", 0, 100);
      ("bar 50=", 50, 100);
      ("bar 100=", 100, 100);
      ("bar over=", 250, 100);
      ("bar 1pct=", 1, 100);
      ("bar unknown=", 10, 0);
    ];
  line "custom linux-tty="
    (boolean (Release.use_custom_progress ~os:"linux" ~stderr_tty:true));
  line "custom linux-notty="
    (boolean (Release.use_custom_progress ~os:"linux" ~stderr_tty:false));
  line "custom windows-tty="
    (boolean (Release.use_custom_progress ~os:"windows" ~stderr_tty:true));
  line "fallback="
    (list_str (Release.download_fallback_argv "https://example.com/x.tgz"));
  line "macos-targets=" (list_str Release.macos_sign_targets);
  line "plist=" Release.cli_entitlements_plist;
  line "identity="
    (opt_str
       (Release.developer_id_identity
          "  1) ABC \"Developer ID Application: Example Inc (TEAM)\" \
           (CSSMERR_TP_CERT_REVOKED)\n\
          \  2) DEF \"Developer ID Application: Other\"\n"));
  line "identity none="
    (opt_str
       (Release.developer_id_identity
          "  1) ABC \"Apple Development: Someone\"\n"));
  line "identity unterminated="
    (opt_str
       (Release.developer_id_identity
          "x \"Developer ID Application: Broken\n\
           y \"Developer ID Application: Good\"\n"));
  line "codesign dry="
    (list_str
       (Release.codesign_argv ~dry_run:true
          ~identity:"Developer ID Application: X"
          ~entitlements_path:"/tmp/ent.plist" ~binary:"/tmp/opencode"));
  line "codesign real="
    (list_str
       (Release.codesign_argv ~dry_run:false
          ~identity:"Developer ID Application: X"
          ~entitlements_path:"/tmp/ent.plist" ~binary:"/tmp/opencode"));
  line "codesign verify="
    (list_str (Release.codesign_verify_argv ~binary:"/tmp/opencode"));
  line "notary="
    (list_str
       (Release.notary_submit_argv ~archive:"/tmp/a.zip" ~key_path:"/tmp/k.p8"
          ~key_id:"KEY1" ~issuer_id:"ISS1"));
  line "stapler="
    (list_str (Release.stapler_argv ~action:"staple" ~target:"/tmp/a.app"));
  line "publisher=" Release.windows_publisher;
  List.iter
    (fun (label, status, has_timestamp) ->
      line label
        (opt_str
           (Release.authenticode_error ~path:"opencode.exe" ~status
              ~has_timestamp)))
    [
      ("authenticode ok=", "Valid", true);
      ("authenticode bad=", "NotSigned", true);
      ("authenticode no-ts=", "Valid", false);
      ("authenticode both=", "HashMismatch", false);
    ];
  line "distributions=" (list_str Release.cli_distributions);
  line "files-base=" (Release.files_base_url ~version:"1.2.3");
  line "publish-body="
    (Json.to_string
       (Release.publish_update_body ~channel:"latest" ~name:"cli"
          ~distribution:"homebrew" ~version:"1.2.3"
          ~metadata:
            (Json.Object
               [ ("package", Json.String "anomalyco/tap/opencode-v2") ])));
  line "publish-url=" Release.publish_update_url;
  line "homebrew="
    (Release.homebrew_formula ~version:"1.2.3" ~sha256_darwin_arm64:"aaa"
       ~sha256_darwin_x64_baseline:"bbb" ~sha256_linux_arm64:"ccc"
       ~sha256_linux_x64_baseline:"ddd");
  line "homebrew-tap=" Release.homebrew_tap_repo;
  line "homebrew-path=" Release.homebrew_formula_path;
  line "homebrew-commit=" (Release.homebrew_commit_message ~version:"1.2.3");
  line "homebrew-metadata=" (Json.to_string Release.homebrew_metadata);
  line "aur-pkgver=" (Release.aur_pkgver ~version:"0.0.0-beta-20261220");
  line "aur-pkgbuild="
    (Release.aur_pkgbuild ~version:"1.2.3-beta" ~sha256_license:"lic"
       ~sha256_shim:"shim" ~sha256_x64:"x64sha" ~sha256_arm64:"armsha");
  line "aur-srcinfo="
    (Release.aur_srcinfo ~version:"1.2.3-beta" ~sha256_license:"lic"
       ~sha256_shim:"shim" ~sha256_x64:"x64sha" ~sha256_arm64:"armsha");
  line "aur-repo=" Release.aur_repo;
  line "aur-metadata=" (Json.to_string Release.aur_metadata);
  line "winget="
    (pairs_str
       (Release.winget_manifests ~version:"1.2.3" ~release_date:"2026-12-20"
          ~sha256_x64_baseline:"abc123" ~sha256_arm64:"def456"));
  line "docker-ref=" (Release.docker_image_ref ~version:"1.2.3");
  line "docker-argv="
    (list_str
       (Release.docker_copy_argv ~version:"1.2.3" ~image_tar:"/tmp/image.tar"));
  line "dry true=" (boolean (Release.dry_run_of_env (Some "true")));
  line "dry false=" (boolean (Release.dry_run_of_env (Some "false")));
  line "dry none=" (boolean (Release.dry_run_of_env None));
  line "dry True=" (boolean (Release.dry_run_of_env (Some "True")))
