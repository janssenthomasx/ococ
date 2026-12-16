open Ocaml_opencode_lib
open Release

let check name cond = if not cond then failwith ("check failed: " ^ name)

let contains haystack needle =
  let rec find i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || find (i + 1))
  in
  find 0

let () =
  (* cross target matrix (build.ts allTargets) *)
  check "12 targets" (List.length all_build_targets = 12);
  check "target names"
    (List.map (build_target_name ~binary:"opencode") all_build_targets
    = [ "opencode-linux-arm64"; "opencode-linux-x64";
        "opencode-linux-x64-baseline"; "opencode-linux-arm64-musl";
        "opencode-linux-x64-musl"; "opencode-linux-x64-baseline-musl";
        "opencode-darwin-arm64"; "opencode-darwin-x64";
        "opencode-darwin-x64-baseline"; "opencode-windows-arm64";
        "opencode-windows-x64"; "opencode-windows-x64-baseline" ]);
  check "suffix"
    (build_target_suffix (List.nth all_build_targets 5)
    = "linux-x64-baseline-musl");
  check "bun target"
    (bun_compile_target (List.nth all_build_targets 11)
    = "bun-windows-x64-baseline");
  check "select requested"
    (match
       select_build_targets ~requested:(Some "darwin-arm64") ~single:false
         ~baseline_flag:false ~host_os:"linux" ~host_arch:"x64"
     with
     | Ok [ t ] -> t.os = "darwin" && t.arch = "arm64"
     | _ -> false);
  check "select unknown verbatim"
    (select_build_targets ~requested:(Some "freebsd-x64") ~single:false
       ~baseline_flag:false ~host_os:"linux" ~host_arch:"x64"
    = Error "Unknown build target: freebsd-x64");
  check "select single host"
    (match
       select_build_targets ~requested:None ~single:true ~baseline_flag:false
         ~host_os:"linux" ~host_arch:"x64"
     with
     | Ok [ t ] -> (not t.baseline) && not t.musl
     | _ -> false);
  check "select single baseline"
    (match
       select_build_targets ~requested:None ~single:true ~baseline_flag:true
         ~host_os:"win32" ~host_arch:"x64"
     with
     | Ok [ t ] -> t.baseline && t.os = "win32"
     | _ -> false);
  check "select single arm64 ignores baseline flag"
    (match
       select_build_targets ~requested:None ~single:true ~baseline_flag:true
         ~host_os:"darwin" ~host_arch:"arm64"
     with
     | Ok [ t ] -> not t.baseline
     | _ -> false);
  check "select all"
    (match
       select_build_targets ~requested:None ~single:false ~baseline_flag:false
         ~host_os:"linux" ~host_arch:"x64"
     with
     | Ok targets -> List.length targets = 12
     | _ -> false);
  check "triples"
    (List.map cross_triple all_build_targets
    = [ "aarch64-linux-gnu"; "x86_64-linux-gnu"; "x86_64-linux-gnu";
        "aarch64-linux-musl"; "x86_64-linux-musl"; "x86_64-linux-musl";
        "aarch64-apple-darwin"; "x86_64-apple-darwin"; "x86_64-apple-darwin";
        "aarch64-w64-mingw32"; "x86_64-w64-mingw32"; "x86_64-w64-mingw32" ]);
  check "parcel watcher musl"
    (parcel_watcher_package (List.nth all_build_targets 4)
    = "@parcel/watcher-linux-x64-musl");
  check "iroh intel mac none"
    (iroh_binding_package (List.nth all_build_targets 7) = None);
  check "iroh windows msvc"
    (iroh_binding_package (List.nth all_build_targets 10)
    = Some "@number0/iroh-win32-x64-msvc");
  (* install progress bar *)
  check "progress unknown length" (progress_bar ~bytes:10 ~length:0 = None);
  check "progress half"
    (progress_bar ~bytes:50 ~length:100
    = Some
        (String.concat "" (List.init 25 (fun _ -> "■"))
        ^ String.concat "" (List.init 25 (fun _ -> "･"))
        ^ "  50%"));
  check "progress clamp"
    (progress_percent ~bytes:200 ~length:100 = Some 100);
  check "progress full"
    (match progress_bar ~bytes:7 ~length:7 with
     | Some bar -> contains bar "100%" && not (contains bar "･")
     | None -> false);
  check "custom progress gating"
    (use_custom_progress ~os:"linux" ~stderr_tty:true
    && not (use_custom_progress ~os:"windows" ~stderr_tty:true)
    && not (use_custom_progress ~os:"linux" ~stderr_tty:false));
  check "fallback argv"
    (download_fallback_argv "https://x/y.tgz"
    = [ "curl"; "-f"; "-#"; "-L"; "--connect-timeout"; "10"; "https://x/y.tgz" ]);
  (* signing shapes *)
  check "macos sign targets"
    (macos_sign_targets
    = [ "darwin-arm64"; "darwin-x64"; "darwin-x64-baseline" ]);
  check "entitlements jit" (contains cli_entitlements_plist "allow-jit");
  check "identity parse"
    (developer_id_identity
       "  1) ABC123 \"Developer ID Application: Anomaly (TEAMID)\"\n     1 valid identities found\n"
    = Some "Developer ID Application: Anomaly (TEAMID)");
  check "identity absent" (developer_id_identity "0 valid identities" = None);
  check "codesign dry adhoc"
    (codesign_argv ~dry_run:true ~identity:"Developer ID Application: X"
       ~entitlements_path:"entitlements/cli.plist" ~binary:"opencode"
    = [ "codesign"; "--force"; "--timestamp=none"; "--options"; "runtime";
        "--entitlements"; "entitlements/cli.plist"; "--sign"; "-"; "opencode" ]);
  check "codesign real timestamp"
    (List.mem "--timestamp"
       (codesign_argv ~dry_run:false ~identity:"Developer ID Application: X"
          ~entitlements_path:"e.plist" ~binary:"opencode"));
  check "codesign verify"
    (codesign_verify_argv ~binary:"opencode"
    = [ "codesign"; "--verify"; "--strict"; "--verbose=2"; "opencode" ]);
  check "notary argv"
    (contains
       (String.concat " "
          (notary_submit_argv ~archive:"a.zip" ~key_path:"k.p8" ~key_id:"K"
             ~issuer_id:"I"))
       "notarytool submit a.zip");
  check "authenticode invalid"
    (authenticode_error ~path:"opencode.exe" ~status:"NotSigned"
       ~has_timestamp:false
    = Some "Invalid Authenticode signature on opencode.exe: NotSigned");
  check "authenticode timestamp"
    (authenticode_error ~path:"opencode.exe" ~status:"Valid"
       ~has_timestamp:false
    = Some "Missing RFC 3161 timestamp on opencode.exe");
  check "authenticode ok"
    (authenticode_error ~path:"opencode.exe" ~status:"Valid"
       ~has_timestamp:true
    = None);
  (* channels *)
  check "distributions no scoop"
    (cli_distributions = [ "npm"; "opencode"; "homebrew"; "aur" ]);
  check "files base"
    (files_base_url ~version:"2.5.1" = "https://opencode.ai/files/bin/2.5.1");
  let formula =
    homebrew_formula ~version:"2.5.1" ~sha256_darwin_arm64:"aa"
      ~sha256_darwin_x64_baseline:"bb" ~sha256_linux_arm64:"cc"
      ~sha256_linux_x64_baseline:"dd"
  in
  check "formula class" (contains formula "class OpencodeV2 < Formula");
  check "formula urls"
    (contains formula
       "url \"https://opencode.ai/files/bin/2.5.1/opencode-darwin-arm64.zip\""
    && contains formula "opencode-linux-x64-baseline.tar.gz"
    && contains formula "depends_on \"ripgrep\""
    && contains formula "conflicts_with \"opencode\"");
  check "formula hashes"
    (contains formula "sha256 \"aa\"" && contains formula "sha256 \"dd\"");
  check "homebrew commit"
    (homebrew_commit_message ~version:"2.5.1"
    = "chore: update opencode-v2 to 2.5.1");
  check "aur pkgver" (aur_pkgver ~version:"0.0.0-beta-1" = "0.0.0.beta.1");
  let pkgbuild =
    aur_pkgbuild ~version:"2.5.1" ~sha256_license:"l" ~sha256_shim:"s"
      ~sha256_x64:"x" ~sha256_arm64:"a"
  in
  check "aur pkgbuild"
    (contains pkgbuild "pkgname=opencode-beta"
    && contains pkgbuild "cli-linux-x64-baseline-2.5.1.tgz"
    && contains pkgbuild "options=('!strip' '!debug')"
    && contains pkgbuild "sha256sums_x86_64=('x')");
  let srcinfo =
    aur_srcinfo ~version:"2.5.1" ~sha256_license:"l" ~sha256_shim:"s"
      ~sha256_x64:"x" ~sha256_arm64:"a"
  in
  check "aur srcinfo"
    (contains srcinfo "pkgbase = opencode-beta"
    && contains srcinfo "\tpkgver = 2.5.1\n"
    && contains srcinfo "pkgname = opencode-beta");
  let manifests =
    winget_manifests ~version:"2.5.1" ~release_date:"2026-12-17"
      ~sha256_x64_baseline:"ab12" ~sha256_arm64:"cd34"
  in
  check "winget three files" (List.length manifests = 3);
  check "winget installer"
    (match List.assoc_opt "Anomaly.OpenCode/Anomaly.OpenCode.installer.yaml"
             manifests with
     | Some text ->
         contains text "InstallerSha256: AB12"
         && contains text "opencode-windows-x64-baseline.zip"
         && contains text "ManifestVersion: 1.12.0"
         && contains text "ReleaseDate: 2026-12-17"
     | None -> false);
  check "docker ref"
    (docker_image_ref ~version:"2.5.1" = "ghcr.io/anomalyco/opencode:2.5.1");
  check "docker argv"
    (docker_copy_argv ~version:"2.5.1" ~image_tar:"opencode-image.tar"
    = [ "skopeo"; "copy"; "--all"; "oci-archive:opencode-image.tar";
        "docker://ghcr.io/anomalyco/opencode:2.5.1" ]);
  check "publish body"
    (match
       publish_update_body ~channel:"latest" ~name:"cli"
         ~distribution:"homebrew" ~version:"2.5.1" ~metadata:homebrew_metadata
     with
     | Json.Object fields ->
         List.assoc_opt "distribution" fields = Some (Json.String "homebrew")
     | _ -> false);
  check "dry run" (dry_run_of_env (Some "true") && not (dry_run_of_env None));
  print_endline "test_release3 ok"
