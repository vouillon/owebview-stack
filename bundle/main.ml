let () =
  let manifest = ref "bundle.sexp" in
  let output = ref None in
  let command = ref None in
  let identity = ref None in
  let timestamp = ref false in
  let usage = "ocaml-bundle (deb|app|dmg) --manifest bundle.sexp --output PATH" in
  let options = [
    "--manifest", Arg.Set_string manifest, "PATH  manifest (default: bundle.sexp)";
    "--output", Arg.String (fun s -> output := Some s), "PATH  output (must not exist)";
    "--sign", Arg.String (fun s -> identity := Some s), "IDENTITY  sign the macOS app (- for ad-hoc)";
    "--timestamp", Arg.Set timestamp, " request a secure timestamp when signing";
  ] in
  Arg.parse options
    (fun s -> match !command with
      | None -> command := Some s
      | Some _ -> raise (Arg.Bad "only one command is supported"))
    usage;
  match !command, !output with
  | Some (("deb" | "app" | "dmg") as command), Some path ->
      (try
         if command = "deb" && (!identity <> None || !timestamp) then
           invalid_arg "signing options are only available for macOS packages";
         let signing = match !identity with
           | None when !timestamp -> invalid_arg "--timestamp requires --sign"
           | None -> None
           | Some identity -> Some (Bundle.Macos.signing ~identity ~timestamp:!timestamp)
         in
         let m = Bundle.Manifest.load !manifest in
         (match command with
          | "deb" -> Bundle.Deb.build ~manifest_path:!manifest ~output:path m
          | "app" -> Bundle.Macos.build ?signing ~manifest_path:!manifest ~output:path m
          | _ -> Bundle.Macos.build_dmg ?signing ~manifest_path:!manifest ~output:path m);
         Printf.printf "Created %s\n%!" path
       with exn ->
         Printf.eprintf "ocaml-bundle: %s\n%!" (Printexc.to_string exn);
         exit 1)
  | _ -> Arg.usage options usage; exit 2
