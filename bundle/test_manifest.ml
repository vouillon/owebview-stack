let manifest extra =
  Sexplib.Sexp.of_string
    (Printf.sprintf
       {|(app (name "Test App") (bundle_id "org.example.test")
          (version "1.2.3-1") (executable "/bin/true")
          (description "A test app") (categories ("Utility"))
          (linux (maintainer "Test Maintainer <test@example.invalid>")
                 (depends ("libc6"))) %s)|} extra)

let parse s = Bundle.Manifest.of_sexp (manifest s)
let linux m = Option.get m.Bundle.Manifest.linux

let rejects label sexp =
  match Bundle.Manifest.of_sexp sexp with
  | _ -> Alcotest.fail (label ^ " was accepted")
  | exception Invalid_argument _ -> ()

let test_valid () =
  let m = parse "" in
  Alcotest.(check string) "id" "org.example.test" m.bundle_id;
  Alcotest.(check (list string)) "depends" [ "libc6" ] (linux m).depends;
  Alcotest.(check bool) "strip defaults off" false (linux m).strip;
  let release = Bundle.Manifest.of_sexp (Sexplib.Sexp.of_string
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (linux (maintainer "Name <a@b>") (strip true) (manpage "app.1")))|}) in
  Alcotest.(check bool) "strip enabled" true (linux release).strip;
  Alcotest.(check (option string)) "manpage" (Some "app.1") (linux release).manpage;
  let windows_only = Bundle.Manifest.of_sexp (Sexplib.Sexp.of_string
    {|(app (name "Windows Test") (bundle_id "org.example.test") (version "1.0")
       (executable "program.exe") (description "test") (windows))|}) in
  Alcotest.(check bool) "windows section" true windows_only.windows;
  Alcotest.(check bool) "no linux section" true (Option.is_none windows_only.linux);
  let windows = parse {|(windows (webview2_bootstrapper "setup.exe"))|} in
  Alcotest.(check (option string)) "WebView2 bootstrapper"
    (Some "setup.exe") windows.windows_webview2_bootstrapper

let test_invalid () =
  List.iter (fun (label, field) -> rejects label (manifest field)) [
    "duplicate", {|(name "Other")|};
    "unsupported", {|(url_schemes ("test"))|};
    "control injection", "(icon \"test\\n.svg\")";
  ];
  List.iter (fun text ->
    rejects "invalid manifest" (Sexplib.Sexp.of_string text)
  ) [
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (linux (maintainer "Name <a@b>") (depends ("libc6, evil"))))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok\nInjected: yes")
       (linux (maintainer "Name <a@b>")))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (linux (maintainer "Name <a@b>") (unknown "value")))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1/../../bad")
       (executable "/bin/true") (description "ok")
       (linux (maintainer "Name <a@b>")))|};
    {|(app (name "x") (bundle_id "../bad") (version "1")
       (executable "/bin/true") (description "ok")
       (linux (maintainer "Name <a@b>")))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (long_description "text\rInjected: value")
       (linux (maintainer "Name <a@b>")))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (linux (maintainer "Name <a@b>") (strip yes)))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (macos (min_version "13.0") (icon "app.svg")))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (macos (min_version "../bad")))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (macos (min_version "13.0") (unsupported "value")))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (windows (webview2_mode evergreen_bootstrapper)))|};
    {|(app (name "x") (bundle_id "org.example.x") (version "1")
       (executable "/bin/true") (description "ok")
       (windows (webview2_bootstrapper "")))|};
  ]

let command_output program args =
  let ic = Unix.open_process_args_in program (Array.of_list (program :: args)) in
  let buffer = Buffer.create 256 in
  (try while true do Buffer.add_string buffer (input_line ic); Buffer.add_char buffer '\n' done
   with End_of_file -> ());
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> Buffer.contents buffer
  | _ -> Alcotest.fail (program ^ " failed")

let contains text part =
  let n = String.length text and m = String.length part in
  let rec search i =
    i + m <= n && (String.sub text i m = part || search (i + 1))
  in
  search 0

let test_deb () =
  if not Sys.win32 && Sys.file_exists "/usr/bin/dpkg-deb" &&
     Sys.file_exists "/usr/bin/dpkg" && Sys.file_exists "/bin/true" then (
    let temp = Filename.temp_dir "ocaml-bundle-test-" "" in
    Fun.protect ~finally:(fun () -> Bundle.Deb.remove_tree temp) (fun () ->
      let icon = Filename.concat temp "icon.svg" in
      Bundle.Deb.write icon {|<svg xmlns="http://www.w3.org/2000/svg"/>|};
      Bundle.Deb.write (Filename.concat temp "copyright") "Copyright information\n";
      Bundle.Deb.write (Filename.concat temp "changelog") "A real changelog\n";
      let base = parse "" in
      let m = { base with icon = Some "icon.svg";
        long_description = Some "More detail.\n\nSecond paragraph.";
        linux = Some { (linux base) with copyright = Some "copyright";
          changelog = Some "changelog"; depends = [ "my-extra-runtime" ] } } in
      let output = Filename.concat temp "out.deb" in
      let build () =
        Bundle.Deb.build ~manifest_path:(Filename.concat temp "bundle.sexp") ~output m
      in
      build ();
      let field = command_output "dpkg-deb" [ "-f"; output; "Package"; "Depends" ] in
      Alcotest.(check bool) "package field" true (contains field "org.example.test");
      Alcotest.(check bool) "discovered libc dependency" true (contains field "libc6 (>= ");
      Alcotest.(check bool) "explicit dependency" true (contains field "my-extra-runtime");
      let desc = command_output "dpkg-deb" [ "-f"; output; "Description" ] in
      Alcotest.(check bool) "long description" true (contains desc "More detail.\n .\n Second paragraph.");
      let contents = command_output "dpkg-deb" [ "--contents"; output ] in
      List.iter (fun path -> Alcotest.(check bool) path true (contains contents path)) [
        "./usr/bin/org.example.test";
        "./usr/share/applications/org.example.test.desktop";
        "./usr/share/icons/hicolor/scalable/apps/org.example.test.svg";
        "./usr/share/doc/org.example.test/copyright";
        "./usr/share/doc/org.example.test/changelog.Debian.gz";
      ];
      let extracted = Filename.concat temp "extracted" in
      ignore (command_output "dpkg-deb" [ "--extract"; output; extracted ]);
      let desktop = Filename.concat extracted "usr/share/applications/org.example.test.desktop" in
      let ic = open_in_bin desktop in
      let content = Fun.protect ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic)) in
      Alcotest.(check bool) "desktop exec" true
        (contains content "Exec=/usr/bin/org.example.test\n");
      Alcotest.(check bool) "desktop icon" true
        (contains content "Icon=org.example.test\n");
      Alcotest.(check int) "desktop mode" 0o644 ((Unix.stat desktop).Unix.st_perm land 0o777);
      let changelog = Filename.concat extracted "usr/share/doc/org.example.test/changelog.Debian.gz" in
      Alcotest.(check string) "changelog contents" "A real changelog\n"
        (command_output "gzip" [ "-dc"; changelog ]);
      let before = Digest.file output in
      (match build () with
       | () -> Alcotest.fail "overwrote existing output"
       | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ());
      Alcotest.(check string) "existing output unchanged" before (Digest.file output);
      (match Bundle.Deb.check_elf icon (Bundle.Deb.architecture ()) with
       | () -> Alcotest.fail "accepted a non-ELF executable"
       | exception Failure _ -> ())))

let test_unknown_library () =
  if not Sys.win32 && Sys.file_exists "/usr/bin/dpkg-shlibdeps" &&
     Sys.file_exists "/usr/bin/cc" then (
    let temp = Filename.temp_dir "ocaml-bundle-unknown-" "" in
    Fun.protect ~finally:(fun () -> Bundle.Deb.remove_tree temp) (fun () ->
      let path = Filename.concat temp in
      Bundle.Deb.write (path "private.c") "int bundle_private(void) { return 0; }\n";
      Bundle.Deb.write (path "main.c") "int bundle_private(void); int main(void) { return bundle_private(); }\n";
      Bundle.Deb.run "cc" [ "-fPIC"; "-shared"; "-Wl,-soname,libbundleprivate.so";
                            "-o"; path "libbundleprivate.so"; path "private.c" ];
      Bundle.Deb.run "cc" [ "-o"; path "program"; path "main.c"; "-L" ^ temp;
                            "-lbundleprivate"; "-Wl,-rpath," ^ temp ];
      let base = parse "" in
      let m = { base with executable = path "program";
        linux = Some { (linux base) with depends = [] } } in
      let output = path "out.deb" in
      (match Bundle.Deb.build ~manifest_path:(path "bundle.sexp") ~output m with
       | () -> Alcotest.fail "accepted an unresolved private library dependency"
       | exception Failure message ->
           Alcotest.(check bool) "rejected custom search path" true
             (contains message "custom library search path"));
      Bundle.Deb.run "cc" [ "-o"; path "program"; path "main.c"; "-L" ^ temp; "-lbundleprivate" ];
      (match Bundle.Deb.build ~manifest_path:(path "bundle.sexp") ~output m with
       | () -> Alcotest.fail "accepted a missing library"
       | exception Failure message ->
           Alcotest.(check bool) "dependency scan failed" true
             (contains message "dpkg-shlibdeps failed"));
      Alcotest.(check bool) "no incomplete output" false (Sys.file_exists output)))

let test_release_files () =
  if not Sys.win32 && Sys.file_exists "/usr/bin/dpkg-shlibdeps" &&
     Sys.file_exists "/usr/bin/cc" && Sys.file_exists "/usr/bin/strip" then (
    let temp = Filename.temp_dir "ocaml-bundle-release-" "" in
    Fun.protect ~finally:(fun () -> Bundle.Deb.remove_tree temp) (fun () ->
      let path = Filename.concat temp in
      Bundle.Deb.write (path "main.c") "int main(void) { return 0; }\n";
      Bundle.Deb.run "cc" [ "-g"; "-o"; path "program"; path "main.c" ];
      let before = Digest.file (path "program") in
      let man = ".TH EXAMPLE 1\n.SH NAME\nexample \\- test program\n" in
      Bundle.Deb.write (path "example.1") man;
      let base = parse "" in
      let m = { base with executable = "program";
        linux = Some { (linux base) with manpage = Some "example.1"; strip = true } } in
      let output = path "out.deb" in
      Bundle.Deb.build ~manifest_path:(path "bundle.sexp") ~output m;
      let extracted = path "extracted" in
      ignore (command_output "dpkg-deb" [ "--extract"; output; extracted ]);
      let binary = Filename.concat extracted "usr/bin/org.example.test" in
      Bundle.Deb.run binary [];
      let sections = command_output "readelf" [ "-S"; binary ] in
      Alcotest.(check bool) "symbol table removed" false (contains sections ".symtab");
      Alcotest.(check string) "source binary unchanged" before (Digest.file (path "program"));
      let manpage = Filename.concat extracted "usr/share/man/man1/org.example.test.1.gz" in
      Alcotest.(check string) "manual contents" man (command_output "gzip" [ "-dc"; manpage ])))

let test_macos_layout () =
  if not Sys.win32 && Sys.file_exists "/bin/true" then (
    let temp = Filename.temp_dir "ocaml-bundle-app-" "" in
    Fun.protect ~finally:(fun () -> Bundle.Deb.remove_tree temp) (fun () ->
      let icon = Filename.concat temp "test.icns" in
      Bundle.Deb.write icon "icns\000\000\000\008";
      let m = Bundle.Manifest.of_sexp (Sexplib.Sexp.of_string
        {|(app (name "App & <Test>") (bundle_id "org.example.test")
           (version "1.2.3") (executable "/bin/true") (description "test")
           (macos (min_version "13.0") (icon "test.icns")))|}) in
      let mac = Option.get m.macos in
      let output = Filename.concat temp "Test.app" in
      let build () =
        Bundle.Macos.assemble ~manifest_path:(Filename.concat temp "bundle.sexp") ~output m mac
      in
      build ();
      let path = Filename.concat output in
      let ic = open_in_bin (path "Contents/Info.plist") in
      let info = Fun.protect ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic)) in
      Alcotest.(check bool) "escaped name" true (contains info "App &amp; &lt;Test&gt;");
      Alcotest.(check bool) "bundle identifier" true (contains info "org.example.test");
      Alcotest.(check bool) "icon present" true (Sys.file_exists (path "Contents/Resources/AppIcon.icns"));
      Alcotest.(check int) "executable mode" 0o755
        ((Unix.stat (path "Contents/MacOS/org.example.test")).Unix.st_perm land 0o777);
      (match build () with
       | () -> Alcotest.fail "overwrote existing application"
       | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ());
      Alcotest.(check bool) "existing plist preserved" true (Sys.file_exists (path "Contents/Info.plist"))))

let test_macos_validation () =
  let valid_headers = [ "Mach header"; "MH_MAGIC_64 X86_64 ALL 0x00 EXECUTE 1 1 PIE" ] in
  Bundle.Macos.check_headers valid_headers;
  (match Bundle.Macos.check_headers (valid_headers @ [ "Mach header"; "MH_MAGIC_64 ARM64 ALL 0x00 DYLIB 1 1" ]) with
   | () -> Alcotest.fail "accepted a non-executable slice"
   | exception Failure _ -> ());
  Bundle.Macos.check_libraries [
    "app:"; "\t/usr/lib/libSystem.B.dylib (compatibility version 1.0.0, current version 1.0.0)";
    "\t/System/Library/Frameworks/Cocoa.framework/Cocoa (compatibility version 1.0.0, current version 1.0.0)"
  ];
  List.iter (fun path ->
    match Bundle.Macos.check_libraries
      [ "\t" ^ path ^ " (compatibility version 1.0.0, current version 1.0.0)" ] with
    | () -> Alcotest.fail ("accepted non-system library " ^ path)
    | exception Failure _ -> ()
  ) [ "/opt/homebrew/lib/libfoo.dylib"; "@rpath/libfoo.dylib"; "/usr/lib/../local/libfoo.dylib" ];
  (match Bundle.Macos.xml_escape "\xff" with
   | _ -> Alcotest.fail "accepted invalid UTF-8"
   | exception Failure _ -> ())

let test_dmg_packaging () =
  if not Sys.win32 then (
    let temp = Filename.temp_dir "ocaml-bundle-dmg-" "" in
    let path = Filename.concat temp in
    let previous_path = Sys.getenv_opt "PATH" |> Option.value ~default:"" in
    Fun.protect
      ~finally:(fun () -> Unix.putenv "PATH" previous_path; Bundle.Deb.remove_tree temp)
      (fun () ->
        let tool = path "hdiutil" in
        Bundle.Deb.write tool
          "#!/bin/sh\n[ \"$1\" = create ] || exit 1\nshift 8\n[ -d \"$1/org.example.test.app\" ] || exit 1\nprintf image > \"$2\"\n";
        Unix.chmod tool 0o755;
        Unix.putenv "PATH" (temp ^ ":" ^ previous_path);
        let make_app app = Unix.mkdir app 0o755 in
        let create output = Bundle.Macos.package_dmg ~output ~bundle_id:"org.example.test" ~make_app () in
        let output = path "test.dmg" in
        create output;
        let ic = open_in_bin output in
        let contents = Fun.protect ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic)) in
        Alcotest.(check string) "image published" "image" contents;
        Alcotest.(check int) "image mode" 0o644 ((Unix.stat output).Unix.st_perm land 0o777);
        (match create output with
         | () -> Alcotest.fail "overwrote an existing image"
         | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ());
        let raced = path "race.dmg" in
        (match Bundle.Macos.package_dmg ~output:raced ~bundle_id:"org.example.test"
                 ~make_app:(fun app -> make_app app; Bundle.Deb.write raced "existing") () with
         | () -> Alcotest.fail "overwrote an image created during packaging"
         | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ());
        let ic = open_in_bin raced in
        let contents = Fun.protect ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic)) in
        Alcotest.(check string) "racing output preserved" "existing" contents;
        let signer = path "codesign" in
        Bundle.Deb.write signer
          "#!/bin/sh\n[ \"$1\" = --force ] && [ \"$2\" = --sign ] && [ \"$3\" = - ] && [ \"$4\" = --timestamp=none ] || exit 1\nprintf signed >> \"$5\"\n";
        Unix.chmod signer 0o755;
        let signing = Bundle.Macos.signing ~identity:"-" ~timestamp:false in
        let signed = path "signed.dmg" in
        Bundle.Macos.package_dmg ~image_signing:signing ~output:signed
          ~bundle_id:"org.example.test" ~make_app ();
        let ic = open_in_bin signed in
        let contents = Fun.protect ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic)) in
        Alcotest.(check string) "image signed before publication" "imagesigned" contents;
        Bundle.Deb.write signer "#!/bin/sh\nexit 1\n";
        Unix.chmod signer 0o755;
        let sign_failed = path "sign-failed.dmg" in
        (match Bundle.Macos.package_dmg ~image_signing:signing ~output:sign_failed
                 ~bundle_id:"org.example.test" ~make_app () with
         | () -> Alcotest.fail "ignored disk-image signing failure"
         | exception Failure message when message = "codesign failed" -> ()
         | exception exn -> raise exn);
        Alcotest.(check bool) "failed signature not published" false (Sys.file_exists sign_failed);
        let failed = path "failure.dmg" in
        (match Bundle.Macos.package_dmg ~output:failed ~bundle_id:"org.example.test"
                 ~make_app:(fun _ -> failwith "app failed") () with
         | () -> Alcotest.fail "ignored app creation failure"
         | exception Failure message when message = "app failed" -> ()
         | exception exn -> raise exn);
        Alcotest.(check bool) "no incomplete image" false (Sys.file_exists failed);
        Bundle.Deb.write tool "#!/bin/sh\nshift 8\nprintf partial > \"$2\"\nexit 1\n";
        Unix.chmod tool 0o755;
        (match create failed with
         | () -> Alcotest.fail "ignored image creation failure"
         | exception Failure message when message = "hdiutil failed" -> ()
         | exception exn -> raise exn);
        Alcotest.(check bool) "no partial image" false (Sys.file_exists failed);
        (match create (path "wrong.zip") with
         | () -> Alcotest.fail "accepted a non-dmg output"
         | exception Failure _ -> ());
        Alcotest.(check bool) "temporary files removed" false
          (Array.exists (String.starts_with ~prefix:".ocaml-bundle-") (Sys.readdir temp))))

let test_macos_signing () =
  if not Sys.win32 && Sys.file_exists "/bin/true" then (
    let temp = Filename.temp_dir "ocaml-bundle-sign-" "" in
    let path = Filename.concat temp in
    let previous_path = Sys.getenv_opt "PATH" |> Option.value ~default:"" in
    let previous_log = Sys.getenv_opt "OCAML_BUNDLE_TEST_SIGN_LOG" |> Option.value ~default:"" in
    Fun.protect
      ~finally:(fun () ->
        Unix.putenv "PATH" previous_path;
        Unix.putenv "OCAML_BUNDLE_TEST_SIGN_LOG" previous_log;
        Bundle.Deb.remove_tree temp)
      (fun () ->
        let tool = path "codesign" in
        let log = path "sign-args" in
        Bundle.Deb.write tool "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$OCAML_BUNDLE_TEST_SIGN_LOG\"\n";
        Unix.chmod tool 0o755;
        Unix.putenv "PATH" (temp ^ ":" ^ previous_path);
        Unix.putenv "OCAML_BUNDLE_TEST_SIGN_LOG" log;
        Bundle.Deb.write (path "entitlements.plist") "<plist/>\n";
        let m = Bundle.Manifest.of_sexp (Sexplib.Sexp.of_string
          {|(app (name "Test") (bundle_id "org.example.test")
             (version "1.0") (executable "/bin/true") (description "test")
             (macos (min_version "13.0") (entitlements "entitlements.plist")))|}) in
        let mac = Option.get m.macos in
        let manifest_path = path "bundle.sexp" in
        let output = path "Signed.app" in
        (match Bundle.Macos.assemble ~manifest_path ~output m mac with
         | () -> Alcotest.fail "ignored entitlements without signing"
         | exception Failure _ -> ());
        Alcotest.(check bool) "no unsigned output" false (Sys.file_exists output);
        let signing = Bundle.Macos.signing ~identity:"-" ~timestamp:false in
        Bundle.Macos.assemble ~signing ~manifest_path ~output m mac;
        let ic = open_in_bin log in
        let args = Fun.protect ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic)) in
        Alcotest.(check bool) "hardened ad-hoc signing" true
          (contains args "--sign\n-\n--options\nruntime\n--timestamp=none\n");
        Alcotest.(check bool) "relative entitlements resolved" true
          (contains args ("--entitlements\n" ^ path "entitlements.plist" ^ "\n"));
        let timestamped = Bundle.Macos.signing ~identity:"Developer ID Application: Example"
            ~timestamp:true in
        Bundle.Macos.assemble ~signing:timestamped ~manifest_path
          ~output:(path "Timestamped.app") m mac;
        let ic = open_in_bin log in
        let args = Fun.protect ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic)) in
        Alcotest.(check bool) "secure timestamp requested" true
          (contains args "--options\nruntime\n--timestamp\n");
        Bundle.Deb.write tool "#!/bin/sh\nexit 1\n";
        Unix.chmod tool 0o755;
        let failed = path "Failed.app" in
        (match Bundle.Macos.assemble ~signing ~manifest_path ~output:failed m mac with
         | () -> Alcotest.fail "ignored codesign failure"
         | exception Failure message when message = "codesign failed" -> ()
         | exception exn -> raise exn);
        Alcotest.(check bool) "failed signature cleaned up" false (Sys.file_exists failed);
        (match Bundle.Macos.signing ~identity:"-" ~timestamp:true with
         | _ -> Alcotest.fail "accepted a timestamp for ad-hoc signing"
         | exception Failure _ -> ())))

let test_dmg_notarization () =
  if not Sys.win32 then (
    let temp = Filename.temp_dir "ocaml-bundle-notary-" "" in
    let path = Filename.concat temp in
    let vars = [ "PATH"; "BUNDLE_TEST_LOG"; "BUNDLE_TEST_STATUS"; "BUNDLE_TEST_FAILURE";
                 "BUNDLE_TEST_REAL_ZIP" ] in
    let previous = List.map (fun v -> v, Option.value ~default:"" (Sys.getenv_opt v)) vars in
    Fun.protect
      ~finally:(fun () ->
        List.iter (fun (v, value) -> Unix.putenv v value) previous;
        Bundle.Deb.remove_tree temp)
      (fun () ->
        let tool name contents =
          let file = path name in
          Bundle.Deb.write file contents;
          Unix.chmod file 0o755
        in
        tool "hdiutil" "#!/bin/sh\nshift 8\nprintf image > \"$2\"\n";
        tool "codesign" {|#!/bin/sh
if [ "$4" = --options ]; then
  [ "$5" = runtime ] && [ "$6" = --timestamp ] || exit 1
  printf signed > "$7/signed"
else
  printf signed >> "$5"
fi
printf 'sign\n' >> "$BUNDLE_TEST_LOG"
|};
        tool "ditto" {|#!/bin/sh
[ "$1" = -c ] && [ "$2" = -k ] && [ "$3" = --sequesterRsrc ] &&
  [ "$4" = --keepParent ] && [ "$(cat "$5/signed")" = signed ] || exit 1
printf 'zip\n' >> "$BUNDLE_TEST_LOG"
[ "$BUNDLE_TEST_FAILURE" != zip ] || exit 1
printf zipped > "$6"
|};
        tool "xcrun" {|#!/bin/sh
if [ "$1" = notarytool ] && [ "$2" = submit ]; then
  case "$3" in
    *.dmg) [ "$(cat "$3")" = imagesigned ] || exit 1 ;;
    *.zip)
      if [ "$BUNDLE_TEST_REAL_ZIP" = yes ]; then
        [ "$(unzip -p "$3" '*/signed')" = signed ] || exit 1
      else
        [ "$(cat "$3")" = zipped ] || exit 1
      fi ;;
    *) exit 1 ;;
  esac
  [ "$4" = --keychain-profile ] && [ "$5" = "profile with spaces" ] && [ "$6" = --wait ] &&
    [ "$7" = --output-format ] && [ "$8" = plist ] || exit 1
  printf 'submit\n' >> "$BUNDLE_TEST_LOG"
  [ "$BUNDLE_TEST_FAILURE" != submit ] || exit 1
  if [ "$BUNDLE_TEST_FAILURE" = parse ]; then
    printf 'not a plist\n'
  else
    printf '%s\n' '<?xml version="1.0" encoding="UTF-8"?>' \
      '<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">' \
      '<plist version="1.0"><dict><key>status</key>' \
      "<string>$BUNDLE_TEST_STATUS</string></dict></plist>"
  fi
elif [ "$1" = stapler ] && [ "$2" = staple ]; then
  printf 'staple\n' >> "$BUNDLE_TEST_LOG"
  [ "$BUNDLE_TEST_FAILURE" != staple ] || exit 1
  if [ -d "$3" ]; then printf stapled > "$3/stapled"; else printf stapled >> "$3"; fi
else
  exit 1
fi
|};
        if not (Sys.file_exists "/usr/bin/sw_vers") then tool "plutil" {|#!/bin/sh
[ "$1" = -extract ] && [ "$2" = status ] && [ "$3" = raw ] &&
  [ "$4" = -o ] && [ "$5" = - ] || exit 1
[ "$BUNDLE_TEST_FAILURE" != parse ] || exit 1
if grep -q '<string>Accepted</string>' "$6"; then echo Accepted; else echo Invalid; fi
|};
        Unix.putenv "PATH" (temp ^ ":" ^ List.assoc "PATH" previous);
        Unix.putenv "BUNDLE_TEST_LOG" (path "log");
        Unix.putenv "BUNDLE_TEST_STATUS" "Accepted";
        Unix.putenv "BUNDLE_TEST_FAILURE" "";
        Unix.putenv "BUNDLE_TEST_REAL_ZIP" "";
        let signing = Bundle.Macos.signing ~identity:"Developer ID Application: Example" ~timestamp:true in
        let make_app app = Unix.mkdir app 0o755 in
        let create output = Bundle.Macos.package_dmg ~image_signing:signing
            ~notary_profile:"profile with spaces" ~output ~bundle_id:"org.example.test" ~make_app () in
        let read file =
          let ic = open_in_bin file in
          Fun.protect ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic))
        in
        let output = path "accepted.dmg" in
        create output;
        Alcotest.(check string) "stapled before publication" "imagesignedstapled" (read output);
        Alcotest.(check string) "sign, submit, staple order" "sign\nsubmit\nstaple\n" (read (path "log"));
        List.iter (fun (stage, status) ->
          Bundle.Deb.write (path "log") "";
          Unix.putenv "BUNDLE_TEST_STATUS" status;
          Unix.putenv "BUNDLE_TEST_FAILURE" stage;
          let output = path (stage ^ ".dmg") in
          (match create output with
           | () -> Alcotest.fail ("ignored notarization failure: " ^ stage)
           | exception Failure _ -> ());
          Alcotest.(check bool) "failed image not published" false (Sys.file_exists output);
          if stage <> "staple" then
            Alcotest.(check bool) "no stapling on failure" false (contains (read (path "log")) "staple")
        ) [ "rejected", "Invalid"; "submit", "Accepted"; "parse", "Accepted"; "staple", "Accepted" ];
        List.iter (fun (profile, image_signing) ->
          match Bundle.Macos.package_dmg ?image_signing ~notary_profile:profile
                  ~output:(path "invalid.dmg") ~bundle_id:"org.example.test" ~make_app () with
          | () -> Alcotest.fail "accepted invalid notarization options"
          | exception Failure _ -> ()
        ) [
          "profile", None;
          "profile", Some (Bundle.Macos.signing ~identity:"-" ~timestamp:false);
          "profile", Some (Bundle.Macos.signing ~identity:"Developer ID Application: Example" ~timestamp:false);
          "-bad", Some signing;
        ];
        Bundle.Deb.write (path "program") "test executable";
        let m = Bundle.Manifest.of_sexp (Sexplib.Sexp.of_string
          {|(app (name "Test") (bundle_id "org.example.test")
             (version "1.0") (executable "program") (description "test")
             (macos (min_version "13.0")))|}) in
        let mac = Option.get m.macos in
        let create_app output = Bundle.Macos.assemble ~signing ~notary_profile:"profile with spaces"
            ~manifest_path:(path "bundle.sexp") ~output m mac in
        Unix.putenv "BUNDLE_TEST_STATUS" "Accepted";
        Unix.putenv "BUNDLE_TEST_FAILURE" "";
        Bundle.Deb.write (path "log") "";
        let app = path "App With Spaces.app" in
        create_app app;
        Alcotest.(check string) "app stapled" "stapled" (read (Filename.concat app "stapled"));
        Alcotest.(check string) "app sign, zip, submit, staple order"
          "sign\nzip\nsubmit\nstaple\n" (read (path "log"));
        (match create_app app with
         | () -> Alcotest.fail "overwrote a notarized app"
         | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ());
        Alcotest.(check string) "existing app preserved" "stapled" (read (Filename.concat app "stapled"));
        List.iter (fun (stage, status) ->
          Bundle.Deb.write (path "log") "";
          Unix.putenv "BUNDLE_TEST_STATUS" status;
          Unix.putenv "BUNDLE_TEST_FAILURE" stage;
          let output = path (stage ^ ".app") in
          (match create_app output with
           | () -> Alcotest.fail ("ignored app notarization failure: " ^ stage)
           | exception Failure _ -> ());
          Alcotest.(check bool) "failed app removed" false (Sys.file_exists output);
          if stage <> "staple" then
            Alcotest.(check bool) "no app stapling on failure" false (contains (read (path "log")) "staple")
        ) [ "zip", "Accepted"; "rejected", "Invalid"; "submit", "Accepted"; "parse", "Accepted"; "staple", "Accepted" ];
        (match Bundle.Macos.assemble ~notary_profile:"profile with spaces"
                 ~manifest_path:(path "bundle.sexp") ~output:(path "unsigned.app") m mac with
         | () -> Alcotest.fail "notarized an unsigned app"
         | exception Failure _ -> ());
        Alcotest.(check bool) "unsigned app not created" false (Sys.file_exists (path "unsigned.app"));
        if Sys.file_exists "/usr/bin/ditto" && Sys.file_exists "/usr/bin/sw_vers" then (
          Sys.remove (path "ditto");
          Unix.putenv "BUNDLE_TEST_STATUS" "Accepted";
          Unix.putenv "BUNDLE_TEST_FAILURE" "";
          Unix.putenv "BUNDLE_TEST_REAL_ZIP" "yes";
          let real_app = path "Real Archive.app" in
          create_app real_app;
          Alcotest.(check string) "real ditto archive accepted" "stapled"
            (read (Filename.concat real_app "stapled"))
        );
        Alcotest.(check bool) "temporary files removed" false
          (Array.exists (String.starts_with ~prefix:".ocaml-bundle-") (Sys.readdir temp))))

let pe_fixture machine magic flags =
  let bytes = Bytes.make 256 '\000' in
  let byte offset value = Bytes.set bytes offset (Char.chr value) in
  let u16 offset value = byte offset (value land 255); byte (offset + 1) (value lsr 8) in
  Bytes.blit_string "MZ" 0 bytes 0 2;
  byte 0x3c 0x80;
  Bytes.blit_string "PE\000\000" 0 bytes 0x80 4;
  u16 0x84 machine;
  u16 0x94 2;
  u16 0x96 flags;
  u16 0x98 magic;
  Bytes.to_string bytes

let test_windows_validation () =
  let temp = Filename.temp_file "ocaml-bundle-pe-" ".exe" in
  Fun.protect ~finally:(fun () -> Sys.remove temp) (fun () ->
    List.iter (fun (machine, magic) ->
      Bundle.Deb.write temp (pe_fixture machine magic 2);
      Bundle.Windows.check_executable temp
    ) [ (0x14c, 0x10b); (0x8664, 0x20b); (0xaa64, 0x20b) ];
    List.iter (fun payload ->
      Bundle.Deb.write temp payload;
      match Bundle.Windows.check_executable temp with
      | () -> Alcotest.fail "accepted invalid PE input"
      | exception Failure _ -> ()
    ) [ "bad"; pe_fixture 0x8664 0x20b 0x2002; pe_fixture 0x8664 0x10b 2 ]);
  let m = parse "(windows)" in
  let nsi = Bundle.Windows.script m in
  Alcotest.(check bool) "per-user install" true (contains nsi "RequestExecutionLevel user");
  Alcotest.(check bool) "nonrecursive uninstall" false (contains nsi "RMDir /r");
  Alcotest.(check bool) "no default bootstrapper" false (contains nsi "webview2-setup.exe");
  let with_runtime = Bundle.Windows.script
      { m with windows_webview2_bootstrapper = Some "bootstrapper.exe" } in
  Alcotest.(check bool) "runtime checked for machine and user" true
    (contains with_runtime "ReadRegStr $0 HKLM" && contains with_runtime "ReadRegStr $0 HKCU");
  Alcotest.(check bool) "bootstrapper failure aborts installation" true
    (contains with_runtime "IfErrors webview2_failed" && contains with_runtime "SetErrorLevel 1");
  (match Bundle.Windows.script { m with name = "bad ${INJECTION}" } with
   | _ -> Alcotest.fail "accepted an NSIS preprocessor injection"
   | exception Failure _ -> ());
  List.iter (fun (thumbprint, timestamp_url) ->
    match Bundle.Windows.signing ~thumbprint ~timestamp_url with
    | _ -> Alcotest.fail "accepted invalid Windows signing options"
    | exception Failure _ | exception Invalid_argument _ -> ()
  ) [
    "not-a-thumbprint", None;
    String.make 39 'A' ^ "G", None;
    String.make 40 'A', Some "http://example.test";
    String.make 40 'A', Some "https://";
    String.make 40 'A', Some "https://invalid host/";
  ];
  let forged : Bundle.Windows.signing = { thumbprint = "bad\" & command"; timestamp_url = None } in
  (match Bundle.Windows.script ~uninstaller_signing:forged m with
   | _ -> Alcotest.fail "accepted an unsafe signing command"
   | exception Failure _ -> ())

let test_windows_packaging () =
  if not Sys.win32 then (
    let temp = Filename.temp_dir "ocaml-bundle-nsis-" "" in
    let path = Filename.concat (Filename.concat temp "alias") in
    let previous_path = Sys.getenv_opt "PATH" |> Option.value ~default:"" in
    let previous_race = Sys.getenv_opt "OCAML_BUNDLE_TEST_RACE" |> Option.value ~default:"" in
    let previous_log = Sys.getenv_opt "OCAML_BUNDLE_TEST_SIGN_LOG" |> Option.value ~default:"" in
    Fun.protect ~finally:(fun () ->
      Unix.putenv "PATH" previous_path;
      Unix.putenv "OCAML_BUNDLE_TEST_RACE" previous_race;
      Unix.putenv "OCAML_BUNDLE_TEST_SIGN_LOG" previous_log;
      Bundle.Deb.remove_tree temp) (fun () ->
      Unix.symlink "." (Filename.concat temp "alias");
      let compiler = Filename.concat temp "makensis" in
      Bundle.Deb.write compiler "#!/bin/sh\ncp program.exe installer.exe\n";
      Unix.chmod compiler 0o755;
      Unix.putenv "PATH" (temp ^ ":" ^ previous_path);
      let payload = pe_fixture 0x8664 0x20b 2 in
      Bundle.Deb.write (path "source.exe") payload;
      let m = { (parse "(windows)") with executable = "source.exe" } in
      let manifest_path = path "bundle.sexp" in
      let output = path "setup.exe" in
      let cwd = Sys.getcwd () in
      Bundle.Windows.package ~manifest_path ~output m;
      Alcotest.(check string) "cwd restored" cwd (Sys.getcwd ());
      let ic = open_in_bin output in
      let actual = Fun.protect ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic)) in
      Alcotest.(check string) "binary output preserved" payload actual;
      Bundle.Deb.write (path "runtime with spaces.exe") payload;
      let runtime_manifest = { m with windows_webview2_bootstrapper = Some "runtime with spaces.exe" } in
      Bundle.Deb.write compiler
        "#!/bin/sh\ncmp program.exe webview2-setup.exe || exit 1\ncp program.exe installer.exe\n";
      Unix.chmod compiler 0o755;
      Bundle.Windows.package ~manifest_path ~output:(path "runtime-setup.exe") runtime_manifest;
      Bundle.Deb.write (path "bad-runtime.exe") "not a PE file";
      (match Bundle.Windows.package ~manifest_path ~output:(path "bad-runtime-setup.exe")
               { m with windows_webview2_bootstrapper = Some "bad-runtime.exe" } with
       | () -> Alcotest.fail "accepted invalid WebView2 bootstrapper"
       | exception Failure _ -> ());
      Alcotest.(check bool) "invalid bootstrapper not published" false
        (Sys.file_exists (path "bad-runtime-setup.exe"));
      (match Bundle.Windows.package ~manifest_path ~output m with
       | () -> Alcotest.fail "overwrote an existing installer"
       | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ());
      let race = path "race.exe" in
      Unix.putenv "OCAML_BUNDLE_TEST_RACE" race;
      Bundle.Deb.write compiler "#!/bin/sh\nprintf existing > \"$OCAML_BUNDLE_TEST_RACE\"\ncp program.exe installer.exe\n";
      Unix.chmod compiler 0o755;
      (match Bundle.Windows.package ~manifest_path ~output:race m with
       | () -> Alcotest.fail "overwrote a racing output"
       | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ());
      let ic = open_in_bin race in
      let actual = Fun.protect ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic)) in
      Alcotest.(check string) "racing output preserved" "existing" actual;
      Alcotest.(check string) "cwd restored after error" cwd (Sys.getcwd ());
      Bundle.Deb.write compiler "#!/bin/sh\ncp program.exe installer.exe\n";
      Unix.chmod compiler 0o755;
      let signer = path "signtool" in
      Bundle.Deb.write signer {|#!/bin/sh
printf '%s\n' "$@" >> "$OCAML_BUNDLE_TEST_SIGN_LOG"
for arg do target="$arg"; done
printf signed >> "$target"
|};
      Unix.chmod signer 0o755;
      let log = path "sign-log" in
      Unix.putenv "OCAML_BUNDLE_TEST_SIGN_LOG" log;
      let thumbprint = String.make 40 'A' in
      let signing = Bundle.Windows.signing ~thumbprint
          ~timestamp_url:(Some "https://timestamp.example.test") in
      Alcotest.(check bool) "uninstaller signer settings" true
        (contains (Bundle.Windows.script ~uninstaller_signing:signing m)
          ("!uninstfinalize 'signtool sign /sha1 " ^ thumbprint ^
           " /fd SHA256 /tr https://timestamp.example.test /td SHA256 \"%1\"' = 0"));
      let signed = path "signed.exe" in
      Bundle.Windows.package ~signing ~manifest_path ~output:signed m;
      let read file =
        let ic = open_in_bin file in
        Fun.protect ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic))
      in
      Alcotest.(check string) "signed before publication" (payload ^ "signed") (read signed);
      Alcotest.(check bool) "timestamp and digest options" true
        (contains (read log) ("sign\n/sha1\n" ^ thumbprint ^
          "\n/fd\nSHA256\n/tr\nhttps://timestamp.example.test\n/td\nSHA256\n"));
      let untimed = Bundle.Windows.signing ~thumbprint ~timestamp_url:None in
      Bundle.Deb.write log "";
      Bundle.Windows.package ~signing:untimed ~manifest_path ~output:(path "untimed.exe") m;
      Alcotest.(check bool) "timestamp omitted" false (contains (read log) "/tr\n");
      Bundle.Deb.write log "";
      let signed_app = path "signed-app.exe" in
      Bundle.Windows.package ~signing ~sign_app:true ~manifest_path ~output:signed_app m;
      Alcotest.(check string) "app signed before installer"
        (payload ^ "signedsigned") (read signed_app);
      Alcotest.(check string) "original app unchanged" payload (read (path "source.exe"));
      let calls = String.split_on_char '\n' (read log) in
      let targets = List.filter (fun line ->
        Filename.basename line = "program.exe" || Filename.basename line = "installer.exe") calls in
      Alcotest.(check (list string)) "app and installer signing order"
        [ "program.exe"; "installer.exe" ] (List.map Filename.basename targets);
      Alcotest.(check int) "timestamp applied to both" 2
        (List.length (List.filter ((=) "/tr") calls));
      (match Bundle.Windows.package ~sign_app:true ~manifest_path ~output:(path "missing-cert.exe") m with
       | () -> Alcotest.fail "signed an app without a certificate"
       | exception Failure _ -> ());
      (match Bundle.Windows.package ~sign_uninstaller:true ~manifest_path
               ~output:(path "missing-uninstaller-cert.exe") m with
       | () -> Alcotest.fail "signed an uninstaller without a certificate"
       | exception Failure _ -> ());
      let unsafe = Bundle.Windows.signing ~thumbprint
          ~timestamp_url:(Some "https://example.test/ts?arg=x&other=y") in
      (match Bundle.Windows.package ~signing:unsafe ~sign_uninstaller:true ~manifest_path
               ~output:(path "unsafe-url.exe") m with
       | () -> Alcotest.fail "accepted shell metacharacters in timestamp URL"
       | exception Failure _ -> ());
      let unsafe_dir = path "unsafe%dir" in
      Unix.mkdir unsafe_dir 0o755;
      (match Bundle.Windows.package ~signing ~sign_uninstaller:true ~manifest_path
               ~output:(Filename.concat unsafe_dir "setup.exe") m with
       | () -> Alcotest.fail "accepted shell metacharacters in temporary path"
       | exception Failure _ -> ());
      Bundle.Deb.write compiler {|#!/bin/sh
[ -n "$TEMP" ] && [ "$TEMP" = "$TMP" ] &&
  [ "$(cd "$TEMP" && pwd -P)" = "$(pwd -P)" ] || exit 1
grep -F '!uninstfinalize' installer.nsi | grep -F 'signtool sign /sha1' | grep -F '"%1"' >/dev/null || exit 1
cp program.exe installer.exe
|};
      Unix.chmod compiler 0o755;
      let before_temp = Sys.getenv_opt "TEMP" and before_tmp = Sys.getenv_opt "TMP" in
      let uninstaller_signed = path "uninstaller-signed.exe" in
      Bundle.Windows.package ~signing ~sign_uninstaller:true ~manifest_path ~output:uninstaller_signed m;
      Alcotest.(check string) "uninstaller signing setup published" (payload ^ "signed") (read uninstaller_signed);
      Alcotest.(check bool) "parent temporary environment unchanged" true
        (before_temp = Sys.getenv_opt "TEMP" && before_tmp = Sys.getenv_opt "TMP");
      Bundle.Deb.write compiler "#!/bin/sh\ncp program.exe installer.exe\n";
      Unix.chmod compiler 0o755;
      Bundle.Deb.write signer "#!/bin/sh\nexit 2\n";
      Unix.chmod signer 0o755;
      let sign_failed = path "sign-failed.exe" in
      (match Bundle.Windows.package ~signing ~manifest_path ~output:sign_failed m with
       | () -> Alcotest.fail "ignored SignTool warning"
       | exception Failure message when message = "signtool failed" -> ()
       | exception exn -> raise exn);
      Alcotest.(check bool) "failed signature not published" false (Sys.file_exists sign_failed);
      let app_sign_failed = path "app-sign-failed.exe" in
      (match Bundle.Windows.package ~signing ~sign_app:true ~manifest_path ~output:app_sign_failed m with
       | () -> Alcotest.fail "ignored app signing failure"
       | exception Failure message when message = "signtool failed" -> ()
       | exception exn -> raise exn);
      Alcotest.(check bool) "app signing failure not published" false (Sys.file_exists app_sign_failed);
      Bundle.Deb.write compiler "#!/bin/sh\nexit 1\n";
      Unix.chmod compiler 0o755;
      let failed = path "failed.exe" in
      (match Bundle.Windows.package ~manifest_path ~output:failed m with
       | () -> Alcotest.fail "ignored NSIS compiler failure"
       | exception Failure message when message = "makensis failed" -> ()
       | exception exn -> raise exn);
      Alcotest.(check bool) "no incomplete installer" false (Sys.file_exists failed);
      Alcotest.(check string) "cwd restored after compiler failure" cwd (Sys.getcwd ());
      Alcotest.(check bool) "temporary files removed" false
        (Array.exists (String.starts_with ~prefix:".ocaml-bundle-") (Sys.readdir temp))))

let test_real_nsis () =
  if Sys.getenv_opt "OCAML_BUNDLE_TEST_REAL_NSIS" = Some "1" then (
    let temp = Filename.temp_dir "ocaml-bundle-real-nsis-" "" in
    let path = Filename.concat temp in
    Fun.protect ~finally:(fun () -> Bundle.Deb.remove_tree temp) (fun () ->
      let payload = pe_fixture 0x8664 0x20b 2 in
      Bundle.Deb.write (path "program.exe") payload;
      Bundle.Deb.write (path "bootstrapper.exe") payload;
      let m = { (parse "(windows)") with executable = "program.exe";
        windows_webview2_bootstrapper = Some "bootstrapper.exe" } in
      let output = path "setup.exe" in
      Bundle.Windows.package ~manifest_path:(path "bundle.sexp") ~output m;
      Alcotest.(check bool) "real NSIS installer created" true (Sys.file_exists output);
      if not Sys.win32 then (
        let previous_path = Option.value ~default:"" (Sys.getenv_opt "PATH") in
        let previous_log = Option.value ~default:"" (Sys.getenv_opt "BUNDLE_REAL_NSIS_LOG") in
        let previous_fail = Option.value ~default:"" (Sys.getenv_opt "BUNDLE_REAL_NSIS_FAIL") in
        let log = path "sign-log" in
        Fun.protect
          ~finally:(fun () ->
            Unix.putenv "PATH" previous_path;
            Unix.putenv "BUNDLE_REAL_NSIS_LOG" previous_log;
            Unix.putenv "BUNDLE_REAL_NSIS_FAIL" previous_fail;
            if Sys.file_exists log then (
              let ic = open_in log in
              let paths = Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
                let rec read acc = match input_line ic with
                  | line -> read (line :: acc) | exception End_of_file -> acc
                in read []) in
              List.iter (fun file ->
                if String.starts_with ~prefix:"/tmp/makensis" file && Sys.file_exists file then Sys.remove file
              ) paths))
          (fun () ->
            let tool = path "signtool" in
            Bundle.Deb.write tool {|#!/bin/sh
for arg do target="$arg"; done
printf '%s\n' "$target" >> "$BUNDLE_REAL_NSIS_LOG"
[ -f "$target" ] || exit 1
[ "$BUNDLE_REAL_NSIS_FAIL" != yes ] || exit 2
|};
            Unix.chmod tool 0o755;
            Unix.putenv "PATH" (temp ^ ":" ^ previous_path);
            Unix.putenv "BUNDLE_REAL_NSIS_LOG" log;
            Unix.putenv "BUNDLE_REAL_NSIS_FAIL" "";
            let signing = Bundle.Windows.signing ~thumbprint:(String.make 40 'A') ~timestamp_url:None in
            Bundle.Windows.package ~signing ~sign_uninstaller:true
              ~manifest_path:(path "bundle.sexp") ~output:(path "signed.exe") m;
            let ic = open_in log in
            let targets = Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
              let rec read acc = match input_line ic with
                | line -> read (line :: acc) | exception End_of_file -> List.rev acc
              in read []) in
            Alcotest.(check int) "real NSIS signs uninstaller and installer" 2 (List.length targets);
            Unix.putenv "BUNDLE_REAL_NSIS_FAIL" "yes";
            let failed = path "failed-uninstaller.exe" in
            (match Bundle.Windows.package ~signing ~sign_uninstaller:true
                     ~manifest_path:(path "bundle.sexp") ~output:failed m with
             | () -> Alcotest.fail "real NSIS ignored uninstaller signing failure"
             | exception Failure message when message = "makensis failed" -> ()
             | exception exn -> raise exn);
            Alcotest.(check bool) "failed uninstaller signing not published" false (Sys.file_exists failed)))))

let test_windows_runtime_installation () =
  match Sys.win32, Sys.getenv_opt "OCAML_BUNDLE_TEST_WV2_FAKE" with
  | true, Some bootstrapper ->
      let temp_dir = Option.value ~default:(Filename.get_temp_dir_name ()) (Sys.getenv_opt "RUNNER_TEMP") in
      let temp = Filename.temp_dir ~temp_dir "bundle-wv2-test-" "" in
      let path = Filename.concat temp in
      let cwd = Sys.getcwd () in
      let vars = [ "OCAML_BUNDLE_TEST_WV2_KEY"; "OCAML_BUNDLE_TEST_WV2_MARKER";
                   "OCAML_BUNDLE_TEST_WV2_MODE" ] in
      let saved = List.map (fun v -> v, Option.value ~default:"" (Sys.getenv_opt v)) vars in
      let key = "Software\\ocaml-bundle-test-" ^ Filename.basename temp in
      let machine_key = key ^ "-machine" in
      let user_key = key ^ "-user" in
      let registry key = "HKCU\\" ^ key in
      let run program args =
        let pid = Unix.create_process program (Array.of_list (program :: args))
            Unix.stdin Unix.stdout Unix.stderr in
        snd (Unix.waitpid [] pid)
      in
      let delete_key key =
        if run "reg.exe" [ "query"; registry key; "/reg:32" ] = Unix.WEXITED 0 then
          ignore (run "reg.exe" [ "delete"; registry key; "/f"; "/reg:32" ])
      in
      let replace text old replacement =
        let b = Buffer.create (String.length text) in
        let n = String.length text and m = String.length old in
        let rec loop i =
          if i >= n then ()
          else if i + m <= n && String.sub text i m = old then (
            Buffer.add_string b replacement; loop (i + m)
          ) else (Buffer.add_char b text.[i]; loop (i + 1))
        in
        loop 0; Buffer.contents b
      in
      Fun.protect
        ~finally:(fun () ->
          Unix.chdir cwd;
          delete_key machine_key;
          delete_key user_key;
          List.iter (fun (v, value) -> Unix.putenv v value) saved;
          Bundle.Deb.remove_tree temp)
        (fun () ->
          let m = { (parse "(windows)") with windows_webview2_bootstrapper = Some "bootstrapper.exe" } in
          let generated = Bundle.Windows.script m in
          let original_key = "Software\\Microsoft\\EdgeUpdate\\Clients\\{F3017226-FE2A-4295-8BDF-00C3A9A7E4C5}" in
          let generated = replace generated
              ("ReadRegStr $0 HKLM \"" ^ original_key ^ "\"")
              ("ReadRegStr $0 HKCU \"" ^ machine_key ^ "\"") in
          let generated = replace generated
              ("ReadRegStr $0 HKCU \"" ^ original_key ^ "\"")
              ("ReadRegStr $0 HKCU \"" ^ user_key ^ "\"") in
          Alcotest.(check bool) "runtime checks use isolated registry keys" true
            (not (contains generated original_key) && contains generated machine_key && contains generated user_key);
          let marker = "  SetOutPath \"$INSTDIR\"\n" in
          let rec find i =
            if i + String.length marker > String.length generated then Alcotest.fail "missing NSIS install section"
            else if String.sub generated i (String.length marker) = marker then i + String.length marker
            else find (i + 1)
          in
          let script = String.sub generated 0 (find 0) ^
            "  File /oname=program.exe \"program.exe\"\nSectionEnd\nSection \"Uninstall\"\nSectionEnd\n" in
          Bundle.Deb.copy bootstrapper (path "webview2-setup.exe") 0o755;
          Bundle.Deb.copy bootstrapper (path "program.exe") 0o755;
          Bundle.Deb.write (path "installer.nsi") script;
          Unix.chdir temp;
          Bundle.Deb.run "makensis" [ "installer.nsi" ];
          Unix.chdir cwd;
          Unix.putenv "OCAML_BUNDLE_TEST_WV2_KEY" user_key;
          let marker_path = path "called" in
          Unix.putenv "OCAML_BUNDLE_TEST_WV2_MARKER" marker_path;
          let install name mode =
            if Sys.file_exists marker_path then Sys.remove marker_path;
            Unix.putenv "OCAML_BUNDLE_TEST_WV2_MODE" mode;
            let directory = path name in
            let result = run (path "installer.exe") [ "/S"; "/D=" ^ directory ] in
            result, Sys.file_exists marker_path, Sys.file_exists (Filename.concat directory "program.exe")
          in
          let set_version key version =
            Alcotest.(check bool) "set test runtime version" true
              (run "reg.exe" [ "add"; registry key; "/v"; "pv"; "/t"; "REG_SZ";
                               "/d"; version; "/f"; "/reg:32" ] = Unix.WEXITED 0)
          in
          set_version machine_key "1.0.0.0";
          Alcotest.(check bool) "machine runtime skips bootstrapper" true
            (install "machine-present" "fail" = (Unix.WEXITED 0, false, true));
          delete_key machine_key;
          set_version user_key "1.0.0.0";
          Alcotest.(check bool) "user runtime skips bootstrapper" true
            (install "user-present" "fail" = (Unix.WEXITED 0, false, true));
          delete_key user_key;
          Alcotest.(check bool) "missing runtime invokes bootstrapper" true
            (install "missing" "success" = (Unix.WEXITED 0, true, true));
          set_version user_key "0.0.0.0";
          Alcotest.(check bool) "zero runtime invokes bootstrapper" true
            (install "zero" "success" = (Unix.WEXITED 0, true, true));
          delete_key user_key;
          let status, called, installed = install "failed" "fail" in
          Alcotest.(check bool) "bootstrapper failure aborts" true
            (status <> Unix.WEXITED 0 && called && not installed);
          let status, called, installed = install "no-registration" "missing" in
          Alcotest.(check bool) "missing registration aborts" true
            (status <> Unix.WEXITED 0 && called && not installed))
  | _ -> ()

let () =
  Alcotest.run "bundle" [
    "manifest", [
      Alcotest.test_case "valid" `Quick test_valid;
      Alcotest.test_case "invalid" `Quick test_invalid;
    ];
    "deb", [
      Alcotest.test_case "structure and no overwrite" `Quick test_deb;
      Alcotest.test_case "unpackaged shared library" `Quick test_unknown_library;
      Alcotest.test_case "stripping and manual page" `Quick test_release_files;
    ];
    "macos", [
      Alcotest.test_case "application layout" `Quick test_macos_layout;
      Alcotest.test_case "Mach-O and plist validation" `Quick test_macos_validation;
      Alcotest.test_case "disk image publication" `Quick test_dmg_packaging;
      Alcotest.test_case "optional code signing" `Quick test_macos_signing;
      Alcotest.test_case "app and disk image notarization" `Quick test_dmg_notarization;
    ];
    "windows", [
      Alcotest.test_case "PE and NSIS validation" `Quick test_windows_validation;
      Alcotest.test_case "installer publication" `Quick test_windows_packaging;
      Alcotest.test_case "real NSIS compilation" `Quick test_real_nsis;
      Alcotest.test_case "WebView2 installer behavior" `Quick test_windows_runtime_installation;
    ];
  ]
