open Owebview_scheme

let runner : Ipc_host.Runner.t =
  { submit = (fun f -> f ()); shutdown = (fun () -> ()) }

let request ?(meth = "GET") ?(query = []) () : Scheme.request =
  { meth; path = "/api/image"; query; headers = []; body = Bytes.empty }

let response state req =
  let result = ref None in
  Gallery.image_handler runner state req (fun r -> result := Some r);
  Option.get !result

let write path contents =
  Out_channel.with_open_bin path (fun oc -> output_string oc contents)

let with_dirs f =
  let a = Filename.temp_dir "gallery-a" "" in
  let b = Filename.temp_dir "gallery-b" "" in
  Fun.protect ~finally:(fun () ->
      Array.iter (fun name -> Sys.remove (Filename.concat a name)) (Sys.readdir a);
      Array.iter (fun name -> Sys.remove (Filename.concat b name)) (Sys.readdir b);
      Sys.rmdir a; Sys.rmdir b)
    (fun () -> f a b)

let catalog state =
  match Gallery.catalog_for state () with
  | Ok c -> c
  | Error e -> Alcotest.fail e

let test_catalog_and_refresh () = with_dirs (fun a b ->
    write (Filename.concat a "B.PNG") "first";
    write (Filename.concat a "ignore.txt") "not an image";
    write (Filename.concat b "second.jpg") "second";
    let state = Gallery.create a in
    let names c = List.map (fun (item : Gallery.asset) -> item.name) c.Gallery.assets in
    Alcotest.(check (list string)) "images only" ["B.PNG"] (names (catalog state));
    write (Filename.concat a "a.webp") "new";
    Alcotest.(check (list string)) "refresh" ["a.webp"; "B.PNG"] (names (catalog state));
    (match Gallery.set_root state b with Ok () -> () | Error e -> Alcotest.fail e);
    Alcotest.(check int) "old image no longer indexed" 404
      (response state (request ~query:["id", "B.PNG"] ())).status;
    let current = catalog state in
    Alcotest.(check string) "new root" (Unix.realpath b) current.root;
    Alcotest.(check (list string)) "new images" ["second.jpg"] (names current);
    Alcotest.(check bool) "invalid folder rejected" true
      (Result.is_error (Gallery.set_root state (Filename.concat b "missing")));
    Alcotest.(check string) "invalid folder leaves root unchanged"
      (Unix.realpath b) (catalog state).root)

let test_binary_and_errors () = with_dirs (fun a _ ->
    write (Filename.concat a "image.png") "\000\001\255";
    let state = Gallery.create a in
    ignore (catalog state);
    let r = response state (request ~query:["id", "image.png"] ()) in
    Alcotest.(check int) "status" 200 r.status;
    Alcotest.(check string) "mime" "image/png" r.content_type;
    (match r.body with
     | Scheme.Bigstring b ->
         Alcotest.(check string) "binary bytes" "\000\001\255"
           (String.init (Bigarray.Array1.dim b) (Bigarray.Array1.get b))
     | Scheme.Bytes _ -> Alcotest.fail "expected binary body");
    Alcotest.(check int) "unknown" 404
      (response state (request ~query:["id", "../image.png"] ())).status;
    Alcotest.(check int) "missing id" 400 (response state (request ())).status;
    Alcotest.(check int) "wrong method" 405
      (response state (request ~meth:"POST" ())).status;
    Sys.remove (Filename.concat a "image.png");
    Alcotest.(check int) "deleted image" 404
      (response state (request ~query:["id", "image.png"] ())).status)

let () =
  Alcotest.run "gallery" [
    "catalog", [
      Alcotest.test_case "refresh and folder changes" `Quick test_catalog_and_refresh;
      Alcotest.test_case "binary and errors" `Quick test_binary_and_errors
    ]
  ]
