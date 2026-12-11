let () =
  let manifest = ref "bundle.sexp" in
  let output = ref None in
  let command = ref None in
  let usage = "ocaml-bundle deb --manifest bundle.sexp --output package.deb" in
  let options = [
    "--manifest", Arg.Set_string manifest, "PATH  manifest (default: bundle.sexp)";
    "--output", Arg.String (fun s -> output := Some s), "PATH  output .deb (must not exist)";
  ] in
  Arg.parse options
    (fun s -> match !command with
      | None -> command := Some s
      | Some _ -> raise (Arg.Bad "only one command is supported"))
    usage;
  match !command, !output with
  | Some "deb", Some path ->
      (try
         let m = Bundle.Manifest.load !manifest in
         Bundle.Deb.build ~manifest_path:!manifest ~output:path m;
         Printf.printf "Created %s\n%!" path
       with exn ->
         Printf.eprintf "ocaml-bundle: %s\n%!" (Printexc.to_string exn);
         exit 1)
  | _ -> Arg.usage options usage; exit 2
