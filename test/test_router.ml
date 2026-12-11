open Owebview_scheme

let req ?(meth = "GET") path : Scheme.request =
  { meth; path; query = []; headers = []; body = Bytes.empty }

let get t path =
  let r = ref None in
  Router.handler t (req path) (fun x -> r := Some x);
  Option.get !r

let t = Router.create [ ("/index.html", "<h1>x</h1>"); ("/a/app.wasm", "\000asm") ]

let test_basic () =
  let r = get t "/" in
  Alcotest.(check int) "index" 200 r.status;
  Alcotest.(check string) "mime" "text/html; charset=utf-8" r.content_type;
  Alcotest.(check bool) "csp" true (List.mem_assoc "Content-Security-Policy" r.headers);
  Alcotest.(check bool) "frames disabled by default" true
    (Str_find.contains (List.assoc "Content-Security-Policy" r.headers) "frame-src 'none'");
  Alcotest.(check string) "wasm" "application/wasm" (get t "/a/app.wasm").content_type;
  Alcotest.(check int) "404" 404 (get t "/nope").status

let test_traversal () =
  List.iter (fun p -> Alcotest.(check int) p 400 (get t p).status)
    [ "/../etc/passwd"; "/a/../../x"; "/a\\..\\x"; "/x\000y" ]

let test_method () =
  let r = ref None in
  Router.handler t (req ~meth:"POST" "/") (fun x -> r := Some x);
  Alcotest.(check int) "405" 405 (Option.get !r).status

let test_head () =
  let t = Router.create [ ("/index.html", "body") ] in
  let r = ref None in
  Router.handler t (req ~meth:"HEAD" "/") (fun x -> r := Some x);
  let r = Option.get !r in
  Alcotest.(check int) "status" 200 r.status;
  match r.body with
  | Scheme.Bytes b -> Alcotest.(check int) "empty response body" 0 (Bytes.length b)
  | Scheme.Bigstring _ -> Alcotest.fail "HEAD response has a body"

let test_dev_dir () =
  let d = Filename.temp_dir "dev" "" in
  Out_channel.with_open_bin (Filename.concat d "index.html") (fun oc -> output_string oc "live");
  let t = Router.create ~dev_dir:d [ ("/index.html", "embedded") ] in
  (match (get t "/").body with Scheme.Bytes b -> Alcotest.(check string) "disk" "live" (Bytes.to_string b)
   | _ -> Alcotest.fail "body");
  Alcotest.(check int) "traversal in dev" 400 (get t "/../x").status

let test_uri () =
  Alcotest.(check (pair string string)) "split" ("/a/b", "x=1") (Scheme.split_uri "app://localhost/a/b?x=1#f");
  Alcotest.(check string) "decode" "a b" (Scheme.percent_decode "a%20b");
  Alcotest.(check bool) "same origin" true
    (Scheme.uri_matches_origin (Scheme.origin ^ "/assets/app.js"));
  Alcotest.(check bool) "case-insensitive host" true
    (Scheme.uri_matches_origin (String.uppercase_ascii Scheme.origin ^ "/index.html"));
  if Sys.win32 then
    Alcotest.(check bool) "default https port" true
      (Scheme.uri_matches_origin "https://app.localhost:443/index.html");
  let scheme, host = match Str_util.split_once Scheme.origin "://" with
    | Some pair -> pair | None -> Alcotest.fail "origin has no authority" in
  List.iter (fun uri ->
      Alcotest.(check bool) uri false (Scheme.uri_matches_origin uri))
    [ Scheme.origin ^ ".evil/index.html";
      scheme ^ "://" ^ host ^ "@evil/index.html";
      Scheme.origin ^ ":1234/index.html";
      "about:blank" ]

let () = Alcotest.run "router" [ ("router", [
  Alcotest.test_case "basic" `Quick test_basic; Alcotest.test_case "traversal" `Quick test_traversal;
  Alcotest.test_case "method" `Quick test_method; Alcotest.test_case "head" `Quick test_head;
  Alcotest.test_case "dev_dir" `Quick test_dev_dir;
  Alcotest.test_case "uri" `Quick test_uri ]) ]
