open Ocaml_opencode_lib
open Release

let check name cond = if not cond then failwith ("check failed: " ^ name)

let probe ?(uname_s = "Linux") ?(uname_m = "x86_64") ?(rosetta = false)
    ?(processor_identifier = "") ?(avx2 = true) ?(cpu_flags = "sse4_2 popcnt avx2")
    ?darwin_avx1 ?(alpine = false) ?(ldd_musl = false) () =
  {
    uname_s;
    uname_m;
    rosetta;
    processor_identifier;
    avx2;
    cpu_flags;
    darwin_avx1;
    alpine;
    ldd_musl;
  }

let () =
  (* channel / version (packages/script) *)
  check "channel env wins"
    (channel_of ~env_channel:(Some "beta") ~env_version:None ~branch:"dev"
    = "beta");
  check "channel latest from version"
    (channel_of ~env_channel:None ~env_version:(Some "2.5.1") ~branch:"dev"
    = "latest");
  check "channel preview version falls to branch"
    (channel_of ~env_channel:None ~env_version:(Some "0.0.0-dev-1")
       ~branch:"dev"
    = "dev");
  check "channel detached"
    (channel_of ~env_channel:None ~env_version:None ~branch:"" = "detached");
  check "channel sanitize"
    (channel_of ~env_channel:None ~env_version:None ~branch:"feat/x y"
    = "feat-x-y");
  check "channel branch prefix"
    (channel_of ~env_channel:None ~env_version:None ~branch:"-wip"
    = "branch--wip");
  check "preview" (is_preview "dev" && not (is_preview "latest"));
  check "build number run"
    (preview_build_number ~run_number:(Some "42") ~run_attempt:(Some "1")
       ~now_iso:"2026-12-17T02:46:00Z"
    = "42");
  check "build number attempt"
    (preview_build_number ~run_number:(Some "42") ~run_attempt:(Some "3")
       ~now_iso:"2026-12-17T02:46:00Z"
    = "42.3");
  check "build number timestamp"
    (preview_build_number ~run_number:None ~run_attempt:None
       ~now_iso:"2026-12-17T02:46:00Z"
    = "202612170246");
  check "version preview"
    (version_of ~env_version:None ~channel:"dev" ~build_number:"42"
    = Ok "0.0.0-dev-42");
  check "version latest requires env"
    (version_of ~env_version:None ~channel:"latest" ~build_number:"42"
    = Error "OPENCODE_VERSION is required for latest-channel builds");
  check "version env"
    (version_of ~env_version:(Some "2.5.1") ~channel:"latest"
       ~build_number:"42"
    = Ok "2.5.1");
  check "release input bump" (release_input_of "minor" = Some (Bump "minor"));
  check "release input explicit"
    (release_input_of "2.5.1" = Some (Explicit "2.5.1"));
  check "release input prerelease"
    (release_input_of "2.5.1-beta.1" = Some (Explicit "2.5.1-beta.1"));
  check "release input dotted"
    (release_input_of "2.5.1.beta" = Some (Explicit "2.5.1.beta"));
  check "release input invalid" (release_input_of "2.5" = None);
  check "release input invalid word" (release_input_of "weekly" = None);

  (* upgrade channel URL *)
  check "update url latest"
    (update_url ~channel:"latest" ~artifact:"cli" ~current:"2.5.1"
       ~brew:false ~brew_core:false
    = "https://opencode.ai/update/api/latest/cli/npm?current=2.5.1");
  check "update url sanitizes channel"
    (update_url ~channel:"feat/x" ~artifact:"cli" ~current:"0.0.0-feat-x-1"
       ~brew:false ~brew_core:false
    = "https://opencode.ai/update/api/feat-x/cli/npm?current=0.0.0-feat-x-1");
  check "update url brew distribution"
    (update_url ~channel:"latest" ~artifact:"cli" ~current:"2.5.1" ~brew:true
       ~brew_core:false
    = "https://opencode.ai/update/api/latest/cli/homebrew?current=2.5.1");
  check "update url brew core"
    (update_url ~channel:"latest" ~artifact:"cli" ~current:"2.5.1" ~brew:true
       ~brew_core:true
    = "https://formulae.brew.sh/api/formula/opencode.json");
  check "latest metadata url"
    (latest_metadata_url = "https://opencode.ai/update/api/latest/cli/npm");

  (* install target detection *)
  check "target linux x64" (target_of_probe (probe ()) = Target "linux-x64");
  check "target baseline"
    (target_of_probe (probe ~avx2:false ()) = Target "linux-x64-baseline");
  check "target musl baseline order"
    (target_of_probe (probe ~avx2:false ~alpine:true ())
    = Target "linux-x64-baseline-musl");
  check "target musl ldd"
    (target_of_probe (probe ~uname_m:"aarch64" ~ldd_musl:true ())
    = Target "linux-arm64-musl");
  check "target rosetta"
    (target_of_probe (probe ~uname_s:"Darwin" ~rosetta:true ())
    = Target "darwin-arm64");
  check "target darwin baseline"
    (target_of_probe (probe ~uname_s:"Darwin" ~avx2:false ())
    = Target "darwin-x64-baseline");
  check "target windows arm suffix"
    (target_of_probe (probe ~uname_s:"MINGW64_NT-10.0-ARM64" ())
    = Target "windows-arm64");
  check "target windows arm identifier"
    (target_of_probe
       (probe ~uname_s:"MSYS_NT-10.0" ~processor_identifier:"ARMv8" ())
    = Target "windows-arm64");
  check "target unsupported"
    (target_of_probe (probe ~uname_s:"FreeBSD" ~uname_m:"amd64" ())
    = Unsupported "Unsupported OS/Arch: freebsd/amd64");
  check "target cpu gate linux"
    (match target_of_probe (probe ~cpu_flags:"sse4_1" ()) with
    | Unsupported_cpu missing ->
        missing = "SSE4.2 and POPCNT (Intel Nehalem, AMD Bulldozer or newer)"
    | _ -> false);
  check "target cpu gate darwin"
    (match
       target_of_probe (probe ~uname_s:"Darwin" ~darwin_avx1:"0" ())
     with
    | Unsupported_cpu missing -> missing = "AVX (Intel Sandy Bridge or newer)"
    | _ -> false);
  check "target cpu gate arm skipped"
    (target_of_probe (probe ~uname_m:"aarch64" ~cpu_flags:"" ())
    = Target "linux-arm64");

  (* npm registry / package naming *)
  check "registry default"
    (resolve_npm_registry None = (default_npm_registry, None));
  check "registry configured strips slash"
    (resolve_npm_registry (Some "https://npm.example.com///")
    = ("https://npm.example.com", None));
  check "registry invalid warns"
    (match resolve_npm_registry (Some "ftp://x") with
    | registry, Some warning ->
        registry = default_npm_registry
        && warning = "Warning: Ignoring invalid npm registry 'ftp://x'"
    | _ -> false);
  check "metadata parse"
    (parse_latest_metadata {|{"version":"2.5.1","package":"@opencode/cli"}|}
    = Some ("2.5.1", "@opencode"));
  check "metadata parse missing" (parse_latest_metadata {|{}|} = None);
  check "package name"
    (package_name ~scope:"@opencode" ~target:"linux-x64"
    = "@opencode/cli-linux-x64");
  check "legacy package name"
    (legacy_package_name ~target:"linux-x64" = "@opencode-ai/cli-linux-x64");
  check "tarball url"
    (tarball_url ~registry:default_npm_registry
       ~package_name:"@opencode/cli-linux-x64" ~target:"linux-x64"
       ~version:"2.5.1"
    = "https://registry.npmjs.org/@opencode/cli-linux-x64/-/cli-linux-x64-2.5.1.tgz");
  check "probe url encodes slash"
    (registry_probe_url ~registry:default_npm_registry
       ~package_name:"@opencode/cli-linux-x64" ~version:"2.5.1"
    = "https://registry.npmjs.org/@opencode%2fcli-linux-x64/2.5.1");
  check "unavailable message"
    (version_unavailable_message ~version:"9.9.9" ~target:"linux-x64"
       ~package_name:"@opencode/cli-linux-x64"
    = "Error: Version 9.9.9 is not available for linux-x64\n\
       Available versions: \
       https://www.npmjs.com/package/@opencode/cli-linux-x64?activeTab=versions");

  (* pack shapes *)
  let wrapper =
    wrapper_package_json ~name:"@opencode/cli" ~command:"opencode"
      ~legacy_command:(Some "opencode2") ~binary:"opencode" ~version:"2.5.1"
      ~license:"MIT"
      ~binaries:[ ("@opencode/cli-linux-x64", "2.5.1") ]
  in
  check "wrapper name" (Json.find "name" wrapper = Some (Json.String "@opencode/cli"));
  check "wrapper bin legacy"
    (match Json.find "bin" wrapper with
    | Some bin ->
        Json.find "opencode" bin = Some (Json.String "./bin/opencode.exe")
        && Json.find "opencode2" bin = Some (Json.String "./bin/opencode.exe")
    | None -> false);
  check "wrapper no source binary when same"
    (Json.find "opencodeSourceBinary" wrapper = None);
  let node_wrapper =
    wrapper_package_json ~name:"@opencode/cli-node" ~command:"opencode2-node"
      ~legacy_command:None ~binary:"opencode2-node" ~version:"2.5.1"
      ~license:"MIT" ~binaries:[]
  in
  check "node wrapper bin"
    (match Json.find "bin" node_wrapper with
    | Some bin ->
        Json.find "opencode2-node" bin
        = Some (Json.String "./bin/opencode2-node.exe")
    | None -> false);
  let binary_pkg =
    binary_package_json ~target:"windows-x64" ~version:"2.5.1" ~license:"MIT"
  in
  check "binary package windows exe"
    (match Json.find "bin" binary_pkg with
    | Some bin ->
        Json.find "opencode" bin = Some (Json.String "./bin/opencode.exe")
    | None -> false);
  check "pack tarball name"
    (pack_tarball_name ~name:"@opencode/cli-linux-x64" ~version:"2.5.1"
    = "opencode-cli-linux-x64-2.5.1.tgz");
  check "archive linux"
    (archive_filename ~binary:"opencode" ~target:"linux-x64-musl"
    = "opencode-linux-x64-musl.tar.gz");
  check "archive darwin zip"
    (archive_filename ~binary:"opencode" ~target:"darwin-arm64"
    = "opencode-darwin-arm64.zip");
  check "archive selection"
    (archives_target ~node_distribution:false ~target:"linux-x64"
    && not (archives_target ~node_distribution:false ~target:"darwin-arm64")
    && archives_target ~node_distribution:true ~target:"darwin-arm64");
  check "binary versions ok"
    (check_binary_versions ~name:"@opencode/cli" ~expected:"2.5.1"
       [ ("@opencode/cli-linux-x64", "2.5.1") ]
    = Ok "2.5.1");
  check "binary versions none"
    (check_binary_versions ~name:"@opencode/cli" ~expected:"2.5.1" []
    = Error "No binary packages found for @opencode/cli");
  check "binary versions mismatch"
    (check_binary_versions ~name:"@opencode/cli" ~expected:"2.5.1"
       [ ("a", "2.5.1"); ("b", "2.5.0") ]
    = Error "Binary package versions do not match for @opencode/cli");
  check "binary versions wrong"
    (check_binary_versions ~name:"@opencode/cli" ~expected:"2.5.1"
       [ ("a", "2.5.0") ]
    = Error "Expected 2.5.1, got 2.5.0 for @opencode/cli");

  (* install layout *)
  check "install dir" (install_dir "/home/u" = "/home/u/.opencode/bin");
  check "shim windows"
    (legacy_shim_name ~os:"windows" = "opencode2.cmd"
    && legacy_shim_content ~os:"windows"
       = "@echo off\n\"%~dp0opencode.exe\" %*\nexit /b %errorlevel%\n");
  check "shell configs zsh"
    (shell_config_files ~home:"/home/u" ~xdg_config_home:"/home/u/.config"
       ~zdotdir:None ~shell:"zsh"
    = [
        "/home/u/.zshrc";
        "/home/u/.zshenv";
        "/home/u/.config/zsh/.zshrc";
        "/home/u/.config/zsh/.zshenv";
      ]);
  check "shell configs unknown defaults bash"
    (shell_config_files ~home:"/home/u" ~xdg_config_home:"/x" ~zdotdir:None
       ~shell:"tcsh"
    = shell_config_files ~home:"/home/u" ~xdg_config_home:"/x" ~zdotdir:None
        ~shell:"tcsh");
  check "new config fish"
    (new_config_file ~home:"/home/u" ~zdotdir:None ~shell:"fish"
    = Some "/home/u/.config/fish/config.fish");
  check "new config bash none"
    (new_config_file ~home:"/home/u" ~zdotdir:None ~shell:"bash" = None);
  check "path command fish"
    (path_command ~shell:"fish" ~install_dir:"/home/u/.opencode/bin"
    = Some "fish_add_path /home/u/.opencode/bin");
  check "path command unknown"
    (path_command ~shell:"tcsh" ~install_dir:"/x" = None);

  print_endline "test_release2 ok"
