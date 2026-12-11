(* owebview-embed DIR > assets.ml : emits [let files = [ ("/path", "contents"); ... ]] *)
let rec walk base rel acc =
  let full = if rel = "" then base else Filename.concat base rel in
  if Sys.is_directory full then
    Array.fold_left (fun acc e -> walk base (if rel = "" then e else rel ^ "/" ^ e) acc)
      acc (let a = Sys.readdir full in Array.sort compare a; a)
  else (rel, In_channel.with_open_bin full In_channel.input_all) :: acc

let () =
  let dir = Sys.argv.(1) in
  print_string "let files = [\n";
  List.iter (fun (p, c) -> Printf.printf "  (%S, %S);\n" ("/" ^ p) c) (List.rev (walk dir "" []));
  print_string "]\n"
