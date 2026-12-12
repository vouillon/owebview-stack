let pkg_config args =
  let tmp = Filename.temp_file "os-secrets-pkg-config" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove tmp) (fun () ->
    let command = Printf.sprintf "pkg-config %s libsecret-1 > %s" args (Filename.quote tmp) in
    if Sys.command command <> 0 then failwith "libsecret-1 development files are required";
    In_channel.with_open_bin tmp In_channel.input_all
    |> String.split_on_char '\n'
    |> String.concat " "
    |> String.split_on_char ' '
    |> List.filter (( <> ) ""))

let () =
  let system = Sys.argv.(1) and what = Sys.argv.(2) in
  let flags =
    match system, what with
    | "linux", "cflags" -> pkg_config "--cflags"
    | "linux", _ -> pkg_config "--libs"
    | "macosx", "cflags" -> []
    | "macosx", _ -> [ "-framework"; "CoreFoundation"; "-framework"; "Security" ]
    | ("mingw" | "mingw64" | "win32"), "cflags" -> []
    | ("mingw" | "mingw64" | "win32"), _ -> [ "-ladvapi32" ]
    | _ -> failwith ("os-secrets: unsupported system " ^ system)
  in
  Printf.printf "(%s)\n" (String.concat " " (List.map (Printf.sprintf "%S") flags))
