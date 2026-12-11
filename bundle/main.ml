let () =
  let manifest = ref "bundle.sexp" in
  let output = ref None in
  let command = ref None in
  let usage = "ocaml-bundle (deb|app|dmg) --manifest bundle.sexp --output PATH" in
  let options = [
    "--manifest", Arg.Set_string manifest, "PATH  manifest (default: bundle.sexp)";
    "--output", Arg.String (fun s -> output := Some s), "PATH  output (must not exist)";
  ] in
  Arg.parse options
    (fun s -> match !command with
      | None -> command := Some s
      | Some _ -> raise (Arg.Bad "only one command is supported"))
    usage;
  match !command, !output with
  | Some (("deb" | "app" | "dmg") as command), Some path ->
      (try
         let m = Bundle.Manifest.load !manifest in
         (match command with
          | "deb" -> Bundle.Deb.build ~manifest_path:!manifest ~output:path m
          | "app" -> Bundle.Macos.build ~manifest_path:!manifest ~output:path m
          | _ -> Bundle.Macos.build_dmg ~manifest_path:!manifest ~output:path m);
         Printf.printf "Created %s\n%!" path
       with exn ->
         Printf.eprintf "ocaml-bundle: %s\n%!" (Printexc.to_string exn);
         exit 1)
  | _ -> Arg.usage options usage; exit 2
