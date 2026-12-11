let manifest extra =
  Sexplib.Sexp.of_string
    (Printf.sprintf
       {|(app (name "Test App") (bundle_id "org.example.test")
          (version "1.2.3-1") (executable "/bin/true")
          (description "A test app") (categories ("Utility"))
          (linux (maintainer "Test Maintainer <test@example.invalid>")
                 (depends ("libc6"))) %s)|} extra)

let parse s = Bundle.Manifest.of_sexp (manifest s)

let rejects label sexp =
  match Bundle.Manifest.of_sexp sexp with
  | _ -> Alcotest.fail (label ^ " was accepted")
  | exception Invalid_argument _ -> ()

let test_valid () =
  let m = parse "" in
  Alcotest.(check string) "id" "org.example.test" m.bundle_id;
  Alcotest.(check (list string)) "depends" [ "libc6" ] m.depends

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
      let m = { (parse "") with icon = Some "icon.svg";
        long_description = Some "More detail.\n\nSecond paragraph.";
        copyright = Some "copyright"; changelog = Some "changelog";
        depends = [ "my-extra-runtime" ] } in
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
      let m = { (parse "") with executable = path "program"; depends = [] } in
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

let () =
  Alcotest.run "bundle" [
    "manifest", [
      Alcotest.test_case "valid" `Quick test_valid;
      Alcotest.test_case "invalid" `Quick test_invalid;
    ];
    "deb", [
      Alcotest.test_case "structure and no overwrite" `Quick test_deb;
      Alcotest.test_case "unpackaged shared library" `Quick test_unknown_library;
    ];
  ]
