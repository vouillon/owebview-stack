let fail fmt = Printf.ksprintf failwith fmt

let run program args =
  let argv = Array.of_list (program :: args) in
  let pid = Unix.create_process program argv Unix.stdin Unix.stdout Unix.stderr in
  match snd (Unix.waitpid [] pid) with
  | Unix.WEXITED 0 -> ()
  | _ -> fail "%s failed" program

let architecture () =
  let ic = Unix.open_process_args_in "dpkg" [| "dpkg"; "--print-architecture" |] in
  let result = try input_line ic with End_of_file -> "" in
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 when result <> "" -> result
  | _ -> fail "could not determine Debian architecture"

let check_elf path arch =
  let ic = open_in_bin path in
  let bytes = Bytes.create 20 in
  let count = Fun.protect ~finally:(fun () -> close_in_noerr ic)
      (fun () -> input ic bytes 0 20) in
  let expected = match arch with
    | "amd64" -> Some (2, 62) | "i386" -> Some (1, 3)
    | "arm64" -> Some (2, 183) | "armhf" -> Some (1, 40)
    | "riscv64" -> Some (2, 243) | _ -> None
  in
  match expected with
  | None -> fail "unsupported build architecture: %s" arch
  | Some (elf_class, machine) ->
      if count < 20 || Bytes.sub_string bytes 0 4 <> "\x7fELF" ||
         Char.code (Bytes.get bytes 4) <> elf_class ||
         Bytes.get bytes 5 <> '\001' ||
         Bytes.get bytes 6 <> '\001' ||
         (Bytes.get bytes 16 <> '\002' && Bytes.get bytes 16 <> '\003') ||
         Bytes.get bytes 17 <> '\000' ||
         Char.code (Bytes.get bytes 18) + 256 * Char.code (Bytes.get bytes 19) <> machine
      then fail "executable is not a Linux ELF binary for %s" arch

let copy src dst mode =
  let ic = open_in_bin src in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    let oc = open_out_bin dst in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
      let buf = Bytes.create 65536 in
      let rec loop () =
        let n = input ic buf 0 (Bytes.length buf) in
        if n > 0 then (output oc buf 0 n; loop ())
      in
      loop ();
      close_out oc);
    Unix.chmod dst mode)

let write path content =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content; close_out oc);
  Unix.chmod path 0o644

let rec remove_tree path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path

let desktop_escape s =
  String.concat "\\\\" (String.split_on_char '\\' s)

let output_lines program args =
  let ic = Unix.open_process_args_in program (Array.of_list (program :: args)) in
  let lines = ref [] in
  (try while true do lines := input_line ic :: !lines done with End_of_file -> ());
  let status = Unix.close_process_in ic in
  if status <> Unix.WEXITED 0 then fail "%s failed" program;
  List.rev !lines

let contains text part =
  let n = String.length text and m = String.length part in
  let rec search i = i + m <= n && (String.sub text i m = part || search (i + 1)) in
  search 0

let check_library_paths executable =
  let lines = output_lines "readelf" [ "-d"; executable ] in
  if List.exists (fun line ->
      contains line "(RPATH)" || contains line "(RUNPATH)" ||
      (contains line "(NEEDED)" && String.contains line '/')) lines
  then fail "executable uses a custom library search path or absolute library reference"

let discovered_dependencies ~temp ~executable =
  check_library_paths executable;
  let stdout_path = Filename.concat temp "shlibdeps.out" in
  let stderr_path = Filename.concat temp "shlibdeps.err" in
  let open_output path = Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600 in
  let stdout_fd = open_output stdout_path in
  let status = Fun.protect ~finally:(fun () -> Unix.close stdout_fd) (fun () ->
    let stderr_fd = open_output stderr_path in
    Fun.protect ~finally:(fun () -> Unix.close stderr_fd) (fun () ->
      let args = [| "env"; "-C"; temp; "LC_ALL=C"; "dpkg-shlibdeps"; "-O"; "-e" ^ executable |] in
      let pid = Unix.create_process "env" args Unix.stdin stdout_fd stderr_fd in
      snd (Unix.waitpid [] pid))) in
  let read path =
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic (in_channel_length ic))
  in
  let diagnostics = read stderr_path in
  if diagnostics <> "" then prerr_string diagnostics;
  if status <> Unix.WEXITED 0 || contains diagnostics "cannot find library" ||
     contains diagnostics "couldn't find library"
  then fail "dpkg-shlibdeps failed; inspect its diagnostics";
  let lines = String.split_on_char '\n' (read stdout_path) |> List.filter ((<>) "") in
  match lines with
  | [] -> []
  | [ line ] when String.starts_with ~prefix:"shlibs:Depends=" line ->
      let value = String.sub line 15 (String.length line - 15) in
      if value = "" then [] else List.map String.trim (String.split_on_char ',' value)
  | _ -> fail "unexpected dpkg-shlibdeps output"

let dependency_name s =
  let name = List.hd (String.split_on_char ' ' s) in
  List.hd (String.split_on_char ':' name)

let compress src dst =
  let fd = Unix.openfile dst [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o644 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
    let args = [| "gzip"; "-n"; "-9"; "-c"; "--"; src |] in
    let pid = Unix.create_process "gzip" args Unix.stdin fd Unix.stderr in
    if snd (Unix.waitpid [] pid) <> Unix.WEXITED 0 then fail "gzip failed");
  Unix.chmod dst 0o644

let description m =
  match m.Manifest.long_description with
  | None -> m.description ^ "\n"
  | Some s ->
      let lines = String.split_on_char '\n' s in
      m.description ^ "\n" ^
      String.concat "" (List.map (fun line ->
        if String.trim line = "" then " .\n"
        else " " ^ line ^ "\n") lines)

let build ~manifest_path ~output (m : Manifest.t) =
  if Sys.win32 then fail "Debian packaging requires Linux and dpkg";
  let linux = match m.linux with Some linux -> linux | None -> fail "manifest requires a linux section" in
  (match Unix.lstat output with
   | _ -> raise (Unix.Unix_error (Unix.EEXIST, "link", output))
   | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ());
  let arch = architecture () in
  run "dpkg" [ "--validate-version"; m.version ];
  let source path =
    if Filename.is_relative path then Filename.concat (Filename.dirname manifest_path) path
    else path
  in
  let exe = source m.executable in
  if (Unix.stat exe).Unix.st_kind <> Unix.S_REG then fail "executable is not a regular file";
  check_elf exe arch;
  let parent = Filename.dirname output in
  let parent = if Filename.is_relative parent then Filename.concat (Sys.getcwd ()) parent else parent in
  let temp = Filename.temp_dir ~temp_dir:parent ~perms:0o700 ".ocaml-bundle-" "" in
  Fun.protect ~finally:(fun () -> remove_tree temp) (fun () ->
    let mkdir p = Unix.mkdir p 0o755; Unix.chmod p 0o755 in
    let sub dir name = Filename.concat dir name in
    let debian_source = sub temp "debian" in mkdir debian_source;
    write (sub debian_source "control")
      (Printf.sprintf
        "Source: %s\nSection: utils\nPriority: optional\nMaintainer: %s\nStandards-Version: 4.7.0\n\nPackage: %s\nArchitecture: any\nDescription: %s\n"
        m.bundle_id linux.maintainer m.bundle_id m.description);
    let root = sub debian_source m.bundle_id in
    mkdir root;
    let debian = sub root "DEBIAN" in mkdir debian;
    let usr = sub root "usr" in mkdir usr;
    let bin = sub usr "bin" in mkdir bin;
    let share = sub usr "share" in mkdir share;
    let apps = sub share "applications" in mkdir apps;
    let staged_exe = sub bin m.bundle_id in
    copy exe staged_exe 0o755;
    let discovered = discovered_dependencies ~temp ~executable:staged_exe in
    if linux.strip then (run "strip" [ "--strip-unneeded"; "--"; staged_exe ];
                     Unix.chmod staged_exe 0o755);
    let depends = discovered @ List.filter
      (fun name -> not (List.exists (fun dep -> dependency_name dep = name) discovered))
      linux.depends in
    let control =
      Printf.sprintf "Package: %s\nVersion: %s\nSection: utils\nPriority: optional\nArchitecture: %s\nMaintainer: %s\n%sDescription: %s"
        m.bundle_id m.version arch linux.maintainer
        (if depends = [] then "" else "Depends: " ^ String.concat ", " depends ^ "\n")
        (description m)
    in
    write (sub debian "control") control;
    let desktop =
      Printf.sprintf "[Desktop Entry]\nType=Application\nName=%s\nComment=%s\nExec=/usr/bin/%s\nTerminal=false\n%s%s"
        (desktop_escape m.name) (desktop_escape m.description) m.bundle_id
        (if m.categories = [] then "" else "Categories=" ^ String.concat ";" m.categories ^ ";\n")
        (match m.icon with None -> "" | Some _ -> "Icon=" ^ m.bundle_id ^ "\n")
    in
    write (sub apps (m.bundle_id ^ ".desktop")) desktop;
    Option.iter (fun icon ->
      let icons = sub share "icons" in mkdir icons;
      let hicolor = sub icons "hicolor" in mkdir hicolor;
      let scalable = sub hicolor "scalable" in mkdir scalable;
      let icon_apps = sub scalable "apps" in mkdir icon_apps;
      copy (source icon) (sub icon_apps (m.bundle_id ^ ".svg")) 0o644
    ) m.icon;
    (match linux.copyright, linux.changelog with
     | None, None -> ()
     | copyright, changelog ->
         let doc = sub share "doc" in mkdir doc;
         let package_doc = sub doc m.bundle_id in mkdir package_doc;
         Option.iter (fun path -> copy (source path) (sub package_doc "copyright") 0o644) copyright;
         Option.iter (fun path -> compress (source path) (sub package_doc "changelog.Debian.gz")) changelog);
    Option.iter (fun path ->
      let man = sub share "man" in mkdir man;
      let man1 = sub man "man1" in mkdir man1;
      compress (source path) (sub man1 (m.bundle_id ^ ".1.gz"))
    ) linux.manpage;
    let archive = sub temp "package.deb" in
    run "dpkg-deb" [ "--build"; "--root-owner-group"; root; archive ];
    Unix.link archive output)
