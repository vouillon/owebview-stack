(* usage: ocaml gen_flags.ml SYSTEM (cflags|libs)
   Prints an sexp list of flags. Pure OCaml: no shell quoting (works on cmd.exe). *)
let pkg_config args =
  let tmp = Filename.temp_file "pc" ".txt" in
  let rc = Sys.command (Printf.sprintf "pkg-config %s webkit2gtk-4.1 > %s" args (Filename.quote tmp)) in
  let s = if rc = 0 then In_channel.with_open_bin tmp In_channel.input_all else "" in
  Sys.remove tmp;
  String.split_on_char ' ' (String.concat " " (String.split_on_char '\n' s))
  |> List.filter (fun x -> x <> "")

let () =
  let sys = Sys.argv.(1) and what = Sys.argv.(2) in
  let flags =
    match sys, what with
    | "linux", "cflags" -> "-std=c++14" :: pkg_config "--cflags"
    | "linux", _ -> pkg_config "--libs" @ [ "-lstdc++" ]
    | "macosx", "cflags" -> [ "-x"; "objective-c++"; "-std=gnu++14"; "-fblocks"; "-fno-objc-arc" ]
    | "macosx", _ -> [ "-lc++"; "-lobjc"; "-framework"; "WebKit"; "-framework"; "Cocoa" ]
    | _, "cflags" ->
        let base = try Sys.getenv "MICROSOFT_WEB_WEBVIEW2" with Not_found ->
          prerr_endline "MICROSOFT_WEB_WEBVIEW2 is not set"; exit 1 in
        [ "-std=c++14"; "-isystem"; base ^ "/build/native/include" ]
    | _, _ -> [ "-lstdc++"; "-lole32"; "-lshlwapi"; "-lshell32"; "-luuid" ]
  in
  print_string ("(" ^ String.concat " " (List.map (Printf.sprintf "%S") flags) ^ ")\n")
