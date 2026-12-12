let () =
  let manifest = ref "bundle.sexp" in
  let output = ref None in
  let command = ref None in
  let identity = ref None in
  let timestamp = ref false in
  let sign_dmg = ref false in
  let notary_profile = ref None in
  let windows_identity = ref None in
  let windows_timestamp = ref None in
  let windows_sign_app = ref false in
  let windows_sign_uninstaller = ref false in
  let usage = "ocaml-bundle (deb|app|dmg|nsis) --manifest bundle.sexp --output PATH" in
  let options = [
    "--manifest", Arg.Set_string manifest, "PATH  manifest (default: bundle.sexp)";
    "--output", Arg.String (fun s -> output := Some s), "PATH  output (must not exist)";
    "--sign", Arg.String (fun s -> identity := Some s), "IDENTITY  sign the macOS app (- for ad-hoc)";
    "--timestamp", Arg.Set timestamp, " request a secure timestamp when signing";
    "--sign-dmg", Arg.Set sign_dmg, " also sign the disk image (requires --sign)";
    "--notary-profile", Arg.String (fun s -> notary_profile := Some s),
      "PROFILE  notarize and staple the signed app or disk image using a keychain profile";
    "--windows-sign", Arg.String (fun s -> windows_identity := Some s),
      "THUMBPRINT  sign the Windows installer with a certificate from the current user's store";
    "--windows-timestamp", Arg.String (fun s -> windows_timestamp := Some s),
      "URL  RFC 3161 HTTPS timestamp server for the Windows installer";
    "--windows-sign-app", Arg.Set windows_sign_app,
      " also sign the packaged app executable (requires --windows-sign)";
    "--windows-sign-uninstaller", Arg.Set windows_sign_uninstaller,
      " also sign the NSIS uninstaller (requires --windows-sign)";
  ] in
  Arg.parse options
    (fun s -> match !command with
      | None -> command := Some s
      | Some _ -> raise (Arg.Bad "only one command is supported"))
    usage;
  match !command, !output with
  | Some (("deb" | "app" | "dmg" | "nsis") as command), Some path ->
      (try
         if (command = "deb" || command = "nsis") &&
            (!identity <> None || !timestamp || !sign_dmg) then
           invalid_arg "signing options are only available for macOS packages";
         if !sign_dmg && command <> "dmg" then invalid_arg "--sign-dmg requires the dmg command";
         if !sign_dmg && !identity = None then invalid_arg "--sign-dmg requires --sign";
         if !notary_profile <> None && command <> "dmg" && command <> "app" then
           invalid_arg "--notary-profile requires the app or dmg command";
         if (!windows_identity <> None || !windows_timestamp <> None || !windows_sign_app ||
             !windows_sign_uninstaller) &&
            command <> "nsis" then
           invalid_arg "Windows signing options require the nsis command";
         if !windows_sign_app && !windows_identity = None then
           invalid_arg "--windows-sign-app requires --windows-sign";
         if !windows_sign_uninstaller && !windows_identity = None then
           invalid_arg "--windows-sign-uninstaller requires --windows-sign";
         let windows_signing = match !windows_identity, !windows_timestamp with
           | None, Some _ -> invalid_arg "--windows-timestamp requires --windows-sign"
           | None, None -> None
           | Some thumbprint, timestamp_url ->
               Some (Bundle.Windows.signing ~thumbprint ~timestamp_url)
         in
         let signing = match !identity with
           | None when !timestamp -> invalid_arg "--timestamp requires --sign"
           | None -> None
           | Some identity -> Some (Bundle.Macos.signing ~identity ~timestamp:!timestamp)
         in
         Option.iter (fun profile ->
           Bundle.Macos.check_notarization ~profile
             ~signing:(if command = "app" || !sign_dmg then signing else None)
         ) !notary_profile;
         let m = Bundle.Manifest.load !manifest in
         (match command with
          | "deb" -> Bundle.Deb.build ~manifest_path:!manifest ~output:path m
          | "app" -> Bundle.Macos.build ?signing ?notary_profile:!notary_profile
              ~manifest_path:!manifest ~output:path m
          | "dmg" -> Bundle.Macos.build_dmg ?signing ~sign_dmg:!sign_dmg
              ?notary_profile:!notary_profile ~manifest_path:!manifest ~output:path m
          | _ -> Bundle.Windows.build ?signing:windows_signing ~sign_app:!windows_sign_app
              ~sign_uninstaller:!windows_sign_uninstaller
              ~manifest_path:!manifest ~output:path m);
         Printf.printf "Created %s\n%!" path
       with exn ->
         Printf.eprintf "ocaml-bundle: %s\n%!" (Printexc.to_string exn);
         exit 1)
  | _ -> Arg.usage options usage; exit 2
