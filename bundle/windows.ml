let fail fmt = Printf.ksprintf failwith fmt

type signing = { thumbprint : string; timestamp_url : string option }

let signing ~thumbprint ~timestamp_url =
  let hex = function '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false in
  if String.length thumbprint <> 40 || not (String.for_all hex thumbprint) then
    fail "Windows signing thumbprint must be 40 hexadecimal characters";
  Option.iter (fun url ->
    Manifest.text "Windows timestamp URL" url;
    if not (String.starts_with ~prefix:"https://" url) ||
       String.length url <= 8 || String.contains url ' ' then
      fail "Windows timestamp URL must be an HTTPS URL"
  ) timestamp_url;
  { thumbprint; timestamp_url }

let check_executable path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    try
      let u16 () = let a = input_byte ic in a lor (input_byte ic lsl 8) in
      let u32 () = let a = u16 () in a lor (u16 () lsl 16) in
      if really_input_string ic 2 <> "MZ" then fail "executable is not a PE file";
      seek_in ic 0x3c;
      let offset = u32 () in
      if offset < 0x40 || offset > in_channel_length ic - 26 then fail "invalid PE header offset";
      seek_in ic offset;
      if really_input_string ic 4 <> "PE\000\000" then fail "invalid PE signature";
      let machine = u16 () in
      seek_in ic (offset + 20);
      let optional_size = u16 () in
      let characteristics = u16 () in
      let magic = u16 () in
      if optional_size < 2 || characteristics land 0x0002 = 0 ||
         characteristics land 0x2000 <> 0 ||
         not (List.mem (machine, magic) [ (0x14c, 0x10b); (0x8664, 0x20b); (0xaa64, 0x20b) ])
      then fail "unsupported PE executable"
    with End_of_file -> fail "truncated PE executable")

let uninstaller_signing_command (config : signing) =
  let config = signing ~thumbprint:config.thumbprint ~timestamp_url:config.timestamp_url in
  let url_args = match config.timestamp_url with
    | None -> ""
    | Some url ->
        let safe = function
          | 'a'..'z' | 'A'..'Z' | '0'..'9' | ':' | '/' | '.' | '-' | '_' -> true
          | _ -> false
        in
        if not (String.for_all safe url) then
          fail "uninstaller signing timestamp URL contains unsupported characters";
        " /tr " ^ url ^ " /td SHA256"
  in
  "!uninstfinalize 'signtool sign /sha1 " ^ config.thumbprint ^
  " /fd SHA256" ^ url_args ^ " \"%1\"' = 0\n"

let script ?uninstaller_signing (m : Manifest.t) =
  if not (String.is_valid_utf_8 m.name) || String.contains m.name '$' ||
     String.contains m.name '"' then
    fail "Windows app name must be UTF-8 and cannot contain $ or double quotes";
  let id = m.bundle_id in
  let key = "Software\\Microsoft\\Windows\\CurrentVersion\\Uninstall\\" ^ id in
  let webview2_check =
    match m.windows_webview2_bootstrapper with
    | None -> "", ""
    | Some _ ->
        let client = "Software\\Microsoft\\EdgeUpdate\\Clients\\{F3017226-FE2A-4295-8BDF-00C3A9A7E4C5}" in
        let read hive label =
          Printf.sprintf
            "  ReadRegStr $0 %s \"%s\" \"pv\"\n  StrCmp $0 \"\" %s\n  ${VersionCompare} \"$0\" \"0.0.0.0\" $1\n  StrCmp $1 \"1\" found\n%s:\n"
            hive client label label
        in
        let functions =
          "!include \"WordFunc.nsh\"\nFunction CheckWebView2\n  SetRegView 32\n" ^
          read "HKLM" "check_user" ^
          read "HKCU" "not_found" ^
          "  StrCpy $R0 0\n  Return\nfound:\n  StrCpy $R0 1\nFunctionEnd\n"
        in
        let install = {|
  Call CheckWebView2
  StrCmp $R0 1 webview2_ready
  InitPluginsDir
  SetOutPath "$PLUGINSDIR"
  ClearErrors
  File /oname=webview2-setup.exe "webview2-setup.exe"
  IfErrors webview2_failed
  ClearErrors
  ExecWait '"$PLUGINSDIR\webview2-setup.exe" /silent /install' $0
  IfErrors webview2_failed
  StrCmp $0 0 0 webview2_failed
  Call CheckWebView2
  StrCmp $R0 1 webview2_ready
webview2_failed:
  SetErrorLevel 1
  MessageBox MB_OK|MB_ICONSTOP "WebView2 Runtime installation failed." /SD IDOK
  Abort
webview2_ready:
|} in
        functions, install
  in
  let functions, webview2_install = webview2_check in
  "\xef\xbb\xbfUnicode true\n" ^
  (match uninstaller_signing with None -> "" | Some signing -> uninstaller_signing_command signing) ^
  functions ^
  Printf.sprintf "Name \"%s\"\n" m.name ^
  "OutFile \"installer.exe\"\n" ^
  Printf.sprintf "InstallDir \"$LOCALAPPDATA\\Programs\\%s\"\n" id ^
  "RequestExecutionLevel user\nPage directory\nPage instfiles\nUninstPage uninstConfirm\nUninstPage instfiles\n" ^
  "Section\n  SetShellVarContext current\n" ^ webview2_install ^ "  SetOutPath \"$INSTDIR\"\n" ^
  Printf.sprintf "  File /oname=%s.exe \"program.exe\"\n" id ^
  Printf.sprintf "  WriteUninstaller \"$INSTDIR\\uninstall-%s.exe\"\n" id ^
  Printf.sprintf "  CreateDirectory \"$SMPROGRAMS\\%s\"\n" id ^
  Printf.sprintf "  CreateShortcut \"$SMPROGRAMS\\%s\\%s.lnk\" \"$INSTDIR\\%s.exe\"\n" id id id ^
  Printf.sprintf "  WriteRegStr HKCU \"%s\" \"DisplayName\" \"%s\"\n" key m.name ^
  Printf.sprintf "  WriteRegStr HKCU \"%s\" \"DisplayVersion\" \"%s\"\n" key m.version ^
  Printf.sprintf "  WriteRegStr HKCU \"%s\" \"UninstallString\" '\"$INSTDIR\\uninstall-%s.exe\"'\n" key id ^
  "SectionEnd\nSection \"Uninstall\"\n  SetShellVarContext current\n" ^
  Printf.sprintf "  Delete \"$SMPROGRAMS\\%s\\%s.lnk\"\n  RMDir \"$SMPROGRAMS\\%s\"\n" id id id ^
  Printf.sprintf "  Delete \"$INSTDIR\\%s.exe\"\n" id ^
  Printf.sprintf "  Delete \"$INSTDIR\\uninstall-%s.exe\"\n  RMDir \"$INSTDIR\"\n" id ^
  Printf.sprintf "  DeleteRegKey HKCU \"%s\"\n" key ^
  "SectionEnd\n"

let publish source output =
  let ic = open_in_bin source in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    let fd = Unix.openfile output [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o644 in
    let oc = Unix.out_channel_of_descr fd in
    set_binary_mode_out oc true;
    let complete = ref false in
    Fun.protect ~finally:(fun () ->
      close_out_noerr oc;
      if not !complete then Unix.unlink output
    ) (fun () ->
      let buf = Bytes.create 65536 in
      let rec loop () =
        let n = input ic buf 0 (Bytes.length buf) in
        if n > 0 then (Stdlib.output oc buf 0 n; loop ())
      in
      loop ();
      close_out oc;
      complete := true))

let sign (signing : signing) path =
  let args = [ "sign"; "/sha1"; signing.thumbprint; "/fd"; "SHA256" ] in
  let args = args @
    (match signing.timestamp_url with
     | None -> []
     | Some url -> [ "/tr"; url; "/td"; "SHA256" ]) in
  Deb.run "signtool" (args @ [ path ])

let package ?signing ?(sign_app = false) ?(sign_uninstaller = false) ~manifest_path ~output (m : Manifest.t) =
  if sign_app && Option.is_none signing then fail "app signing requires a Windows signing certificate";
  if sign_uninstaller && Option.is_none signing then fail "uninstaller signing requires a Windows signing certificate";
  if not m.windows then fail "manifest requires a windows section";
  if not (Filename.check_suffix output ".exe") then fail "output must end in .exe";
  (match Unix.lstat output with
   | _ -> raise (Unix.Unix_error (Unix.EEXIST, "open", output))
   | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ());
  let source =
    if Filename.is_relative m.executable then Filename.concat (Filename.dirname manifest_path) m.executable
    else m.executable
  in
  if (Unix.stat source).Unix.st_kind <> Unix.S_REG then fail "executable is not a regular file";
  check_executable source;
  let bootstrapper = Option.map (fun path ->
    let path = if Filename.is_relative path then Filename.concat (Filename.dirname manifest_path) path else path in
    if (Unix.stat path).Unix.st_kind <> Unix.S_REG then fail "WebView2 bootstrapper is not a regular file";
    check_executable path;
    path
  ) m.windows_webview2_bootstrapper in
  let nsi = script ?uninstaller_signing:(if sign_uninstaller then signing else None) m in
  let parent = Filename.dirname output in
  let parent = if Filename.is_relative parent then Filename.concat (Sys.getcwd ()) parent else parent in
  if sign_uninstaller && String.exists
       (fun c -> c = '%' || c = '!' || c = '"' || Char.code c < 32 ||
         (not Sys.win32 && (c = '$' || c = '`' || c = '\\'))) parent then
    fail "uninstaller signing does not support shell metacharacters in output paths";
  let temp = Filename.temp_dir ~temp_dir:parent ~perms:0o700 ".ocaml-bundle-" "" in
  Fun.protect ~finally:(fun () -> Deb.remove_tree temp) (fun () ->
    let program = Filename.concat temp "program.exe" in
    Deb.copy source program 0o755;
    Option.iter (fun path -> Deb.copy path (Filename.concat temp "webview2-setup.exe") 0o755) bootstrapper;
    if sign_app then Option.iter (fun signing -> sign signing program) signing;
    Deb.write (Filename.concat temp "installer.nsi") nsi;
    let cwd = Sys.getcwd () in
    Fun.protect ~finally:(fun () -> Unix.chdir cwd) (fun () ->
      Unix.chdir temp;
      if sign_uninstaller then (
        let is_temp_var entry =
          let entry = String.uppercase_ascii entry in
          String.starts_with ~prefix:"TEMP=" entry || String.starts_with ~prefix:"TMP=" entry
        in
        let env = Unix.environment () |> Array.to_list |> List.filter (fun e -> not (is_temp_var e)) in
        let env = Array.of_list (("TEMP=" ^ temp) :: ("TMP=" ^ temp) :: env) in
        let pid = Unix.create_process_env "makensis" [| "makensis"; "installer.nsi" |] env
            Unix.stdin Unix.stdout Unix.stderr in
        if snd (Unix.waitpid [] pid) <> Unix.WEXITED 0 then fail "makensis failed"
      ) else Deb.run "makensis" [ "installer.nsi" ]);
    let installer = Filename.concat temp "installer.exe" in
    Option.iter (fun signing -> sign signing installer) signing;
    publish installer output)

let build ?signing ?sign_app ?sign_uninstaller ~manifest_path ~output m =
  if not Sys.win32 then fail "NSIS packaging requires Windows";
  package ?signing ?sign_app ?sign_uninstaller ~manifest_path ~output m
