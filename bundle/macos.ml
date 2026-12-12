let fail fmt = Printf.ksprintf failwith fmt

type signing = { identity : string; timestamp : bool }

let signing ~identity ~timestamp =
  Manifest.text "signing identity" identity;
  if identity = "-" && timestamp then fail "ad-hoc signatures cannot use a secure timestamp";
  { identity; timestamp }

let check_notarization ~profile ~signing =
  Manifest.text "notary keychain profile" profile;
  if String.starts_with ~prefix:"-" profile then fail "invalid notary keychain profile";
  match signing with
  | Some { identity; timestamp = true } when identity <> "-" -> ()
  | _ -> fail "notarization requires signing with a secure timestamp"

let xml_escape s =
  if not (String.is_valid_utf_8 s) then fail "plist text must be valid UTF-8";
  let rec check i =
    if i < String.length s then (
      let decoded = String.get_utf_8_uchar s i in
      let c = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
      if c = 0xfffe || c = 0xffff then fail "plist text contains an invalid XML character";
      check (i + Uchar.utf_decode_length decoded))
  in
  check 0;
  let b = Buffer.create (String.length s) in
  String.iter (function
    | '&' -> Buffer.add_string b "&amp;"
    | '<' -> Buffer.add_string b "&lt;"
    | '>' -> Buffer.add_string b "&gt;"
    | '"' -> Buffer.add_string b "&quot;"
    | '\'' -> Buffer.add_string b "&apos;"
    | c -> Buffer.add_char b c) s;
  Buffer.contents b

let plist (m : Manifest.t) (mac : Manifest.macos) =
  let pair key value =
    Printf.sprintf "  <key>%s</key><string>%s</string>\n" key (xml_escape value)
  in
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n" ^
  "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n" ^
  "<plist version=\"1.0\"><dict>\n" ^
  pair "CFBundleExecutable" m.bundle_id ^
  pair "CFBundleIdentifier" m.bundle_id ^
  pair "CFBundleName" m.name ^
  pair "CFBundleDisplayName" m.name ^
  pair "CFBundlePackageType" "APPL" ^
  pair "CFBundleVersion" m.version ^
  pair "CFBundleShortVersionString" m.version ^
  pair "LSMinimumSystemVersion" mac.min_version ^
  (match mac.icon with None -> "" | Some _ -> pair "CFBundleIconFile" "AppIcon.icns") ^
  "  <key>NSHighResolutionCapable</key><true/>\n</dict></plist>\n"

let system_library path =
  (String.starts_with ~prefix:"/usr/lib/" path ||
   String.starts_with ~prefix:"/System/Library/" path) &&
  not (List.exists (fun segment -> segment = "." || segment = "..")
         (String.split_on_char '/' path))

let check_headers lines =
  let headers = List.length (List.filter (fun line -> String.trim line = "Mach header") lines) in
  let executable = List.length (List.filter (fun line ->
    String.map (fun c -> if c = '\t' then ' ' else c) (String.trim line)
    |> String.split_on_char ' ' |> List.filter ((<>) "")
    |> fun words -> List.nth_opt words 4 = Some "EXECUTE") lines) in
  if headers = 0 || headers <> executable then fail "executable must contain only Mach-O executable slices"

let check_libraries lines =
  List.iter (fun line ->
    if String.length line > 0 && (line.[0] = '\t' || line.[0] = ' ') then (
      let line = String.trim line in
      let marker = " (compatibility version " in
      let rec find i =
        if i + String.length marker > String.length line then None
        else if String.sub line i (String.length marker) = marker then Some i
        else find (i + 1)
      in
      match find 0 with
      | None -> fail "unrecognized otool library output: %s" line
      | Some i ->
          let path = String.sub line 0 i in
          if not (system_library path) then fail "non-system dynamic library: %s" path
    ) else if String.trim line <> "" && not (String.ends_with ~suffix:":" (String.trim line))
    then fail "unrecognized otool library output: %s" line) lines

let check_icon path =
  let ic = open_in_bin path in
  let magic = Fun.protect ~finally:(fun () -> close_in_noerr ic)
      (fun () -> try really_input_string ic 4 with End_of_file -> "") in
  if magic <> "icns" then fail "macOS icon is not an .icns file"

let submit_notarization ~profile archive =
  let args = [| "xcrun"; "notarytool"; "submit"; archive; "--keychain-profile"; profile;
                "--wait"; "--output-format"; "plist" |] in
  let ic = Unix.open_process_args_in "xcrun" args in
  let lines = ref [] in
  (try while true do lines := input_line ic :: !lines done with End_of_file -> ());
  let status = Unix.close_process_in ic in
  let result = String.concat "\n" (List.rev !lines) ^ "\n" in
  if status <> Unix.WEXITED 0 then (
    prerr_string result;
    fail "notarytool submit failed"
  );
  result

let notarize ~profile ~temp ~archive ~target =
  let result = submit_notarization ~profile archive in
  let report = Filename.concat temp "notary-result.plist" in
  Deb.write report result;
  let status =
    try Deb.output_lines "plutil" [ "-extract"; "status"; "raw"; "-o"; "-"; report ]
    with exn -> prerr_string result; raise exn
  in
  if status <> [ "Accepted" ] then (
    prerr_string result;
    fail "notarization was not accepted"
  );
  Deb.run "xcrun" [ "stapler"; "staple"; target ]

let assemble ?signing ?notary_profile ~manifest_path ~output (m : Manifest.t) (mac : Manifest.macos) =
  Option.iter (fun profile -> check_notarization ~profile ~signing) notary_profile;
  if not (Filename.check_suffix output ".app") then fail "output must end in .app";
  Manifest.numeric_version "macOS version" m.version;
  let source path =
    if Filename.is_relative path then Filename.concat (Filename.dirname manifest_path) path
    else path
  in
  let exe = source m.executable in
  if (Unix.stat exe).Unix.st_kind <> Unix.S_REG then fail "executable is not a regular file";
  Option.iter (fun path -> check_icon (source path)) mac.icon;
  let entitlements = Option.map source mac.entitlements in
  (match signing, entitlements with
   | None, Some _ -> fail "entitlements require a signing identity"
   | _, Some path when (Unix.stat path).Unix.st_kind <> Unix.S_REG ->
       fail "entitlements must be a regular file"
   | _ -> ());
  let info = plist m mac in
  Unix.mkdir output 0o755;
  let complete = ref false in
  Fun.protect ~finally:(fun () -> if not !complete then Deb.remove_tree output) (fun () ->
    Unix.chmod output 0o755;
    let mkdir path = Unix.mkdir path 0o755; Unix.chmod path 0o755 in
    let contents = Filename.concat output "Contents" in mkdir contents;
    let bin = Filename.concat contents "MacOS" in mkdir bin;
    let resources = Filename.concat contents "Resources" in mkdir resources;
    Deb.copy exe (Filename.concat bin m.bundle_id) 0o755;
    Deb.write (Filename.concat contents "Info.plist") info;
    Option.iter (fun path ->
      Deb.copy (source path) (Filename.concat resources "AppIcon.icns") 0o644
    ) mac.icon;
    Option.iter (fun (signing : signing) ->
      let args = [ "--force"; "--sign"; signing.identity; "--options"; "runtime";
                   (if signing.timestamp then "--timestamp" else "--timestamp=none") ] in
      let args = args @
        (match entitlements with None -> [] | Some path -> [ "--entitlements"; path ]) in
      Deb.run "codesign" (args @ [ output ])
    ) signing;
    Option.iter (fun profile ->
      let app = if Filename.is_relative output then Filename.concat (Sys.getcwd ()) output else output in
      let temp = Filename.temp_dir ~temp_dir:(Filename.dirname app) ~perms:0o700 ".ocaml-bundle-" "" in
      Fun.protect ~finally:(fun () -> Deb.remove_tree temp) (fun () ->
        let archive = Filename.concat temp "app.zip" in
        Deb.run "ditto" [ "-c"; "-k"; "--sequesterRsrc"; "--keepParent"; app; archive ];
        notarize ~profile ~temp ~archive ~target:app)
    ) notary_profile;
    complete := true)

let build ?signing ?notary_profile ~manifest_path ~output (m : Manifest.t) =
  Option.iter (fun profile -> check_notarization ~profile ~signing) notary_profile;
  let mac = match m.macos with Some mac -> mac | None -> fail "manifest requires a macos section" in
  if Sys.win32 || not (Sys.file_exists "/usr/bin/sw_vers") then
    fail "macOS app packaging requires macOS and otool";
  let exe =
    if Filename.is_relative m.executable then Filename.concat (Filename.dirname manifest_path) m.executable
    else m.executable
  in
  check_headers (Deb.output_lines "otool" [ "-arch"; "all"; "-hv"; exe ]);
  check_libraries (Deb.output_lines "otool" [ "-arch"; "all"; "-L"; exe ]);
  assemble ?signing ?notary_profile ~manifest_path ~output m mac

let package_dmg ?image_signing ?notary_profile ~output ~bundle_id ~make_app () =
  Option.iter (fun profile -> check_notarization ~profile ~signing:image_signing) notary_profile;
  if not (Filename.check_suffix output ".dmg") then fail "output must end in .dmg";
  (match Unix.lstat output with
   | _ -> raise (Unix.Unix_error (Unix.EEXIST, "link", output))
   | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ());
  let parent = Filename.dirname output in
  let parent = if Filename.is_relative parent then Filename.concat (Sys.getcwd ()) parent else parent in
  let temp = Filename.temp_dir ~temp_dir:parent ~perms:0o700 ".ocaml-bundle-" "" in
  Fun.protect ~finally:(fun () -> Deb.remove_tree temp) (fun () ->
    let volume = Filename.concat temp "volume" in
    Unix.mkdir volume 0o755;
    Unix.chmod volume 0o755;
    make_app (Filename.concat volume (bundle_id ^ ".app"));
    let image = Filename.concat temp "image.dmg" in
    Deb.run "hdiutil" [ "create"; "-format"; "UDZO"; "-fs"; "HFS+";
                        "-volname"; bundle_id; "-srcfolder"; volume; image ];
    Option.iter (fun (signing : signing) ->
      Deb.run "codesign" [ "--force"; "--sign"; signing.identity;
                            (if signing.timestamp then "--timestamp" else "--timestamp=none");
                            image ]
    ) image_signing;
    Option.iter (fun profile -> notarize ~profile ~temp ~archive:image ~target:image) notary_profile;
    Unix.chmod image 0o644;
    Unix.link image output)

let build_dmg ?signing ?(sign_dmg = false) ?notary_profile ~manifest_path ~output (m : Manifest.t) =
  if sign_dmg && Option.is_none signing then fail "disk-image signing requires a signing identity";
  let image_signing = if sign_dmg then signing else None in
  Option.iter (fun profile -> check_notarization ~profile ~signing:image_signing) notary_profile;
  package_dmg ?image_signing ?notary_profile ~output ~bundle_id:m.bundle_id
    ~make_app:(fun app -> build ?signing ~manifest_path ~output:app m) ()
