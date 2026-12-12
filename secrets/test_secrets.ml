let invalid f =
  match f () with
  | _ -> Alcotest.fail "accepted invalid input"
  | exception Invalid_argument _ -> ()

let test_validation () =
  let secret = Bytes.of_string "test" in
  invalid (fun () -> Os_secrets.set ~service:"" ~account:"a" secret);
  invalid (fun () -> Os_secrets.get ~service:"s" ~account:"");
  invalid (fun () -> Os_secrets.delete ~service:(String.make 513 's') ~account:"a");
  invalid (fun () -> Os_secrets.set ~service:"s" ~account:"a" (Bytes.make 2561 'x'))

let test_store () =
  if Sys.getenv_opt "OS_SECRETS_TEST_INTEGRATION" <> Some "1" then Alcotest.skip ();
    let service = Printf.sprintf "os-secrets-test-%d-%.0f" (Unix.getpid ()) (Unix.gettimeofday () *. 1e6) in
    let account = "account\000with\255bytes" and other = "other" in
    let other_service = service ^ "-other" in
    let cleanup () =
      Os_secrets.delete ~service ~account;
      Os_secrets.delete ~service ~account:other;
      Os_secrets.delete ~service:other_service ~account
    in
    Fun.protect ~finally:cleanup (fun () ->
      Alcotest.(check (option bytes)) "missing" None (Os_secrets.get ~service ~account);
      Os_secrets.delete ~service ~account;
      let first = Bytes.of_string "\000\255hello\000" in
      Os_secrets.set ~service ~account first;
      Alcotest.(check (option bytes)) "binary roundtrip" (Some first) (Os_secrets.get ~service ~account);
      Os_secrets.set ~service ~account:other (Bytes.of_string "other");
      Os_secrets.set ~service:other_service ~account (Bytes.of_string "other service");
      let replacement = Bytes.make 2560 '\254' in
      Os_secrets.set ~service ~account replacement;
      Alcotest.(check (option bytes)) "replacement" (Some replacement) (Os_secrets.get ~service ~account);
      Alcotest.(check (option bytes)) "other account intact" (Some (Bytes.of_string "other"))
        (Os_secrets.get ~service ~account:other);
      Alcotest.(check (option bytes)) "other service intact" (Some (Bytes.of_string "other service"))
        (Os_secrets.get ~service:other_service ~account);
      Os_secrets.set ~service ~account (Bytes.create 0);
      Alcotest.(check (option bytes)) "empty secret" (Some (Bytes.create 0)) (Os_secrets.get ~service ~account);
      Os_secrets.delete ~service ~account;
      Alcotest.(check (option bytes)) "deleted" None (Os_secrets.get ~service ~account);
      Os_secrets.delete ~service ~account)

let test_unavailable () =
  if Sys.getenv_opt "OS_SECRETS_TEST_UNAVAILABLE" <> Some "1" then Alcotest.skip ();
  let fails f =
    match f () with
    | _ -> Alcotest.fail "unavailable store was treated as successful"
    | exception Failure _ -> ()
  in
  fails (fun () -> Os_secrets.get ~service:"unavailable" ~account:"test");
  fails (fun () -> Os_secrets.set ~service:"unavailable" ~account:"test" (Bytes.of_string "test"));
  fails (fun () -> Os_secrets.delete ~service:"unavailable" ~account:"test")

let () =
  Alcotest.run "os-secrets" [
    "validation", [ Alcotest.test_case "invalid input" `Quick test_validation ];
    "store", [ Alcotest.test_case "system credential store" `Quick test_store ];
    "failure", [ Alcotest.test_case "unavailable store" `Quick test_unavailable ];
  ]
