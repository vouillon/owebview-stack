open Ipc

type err = Not_found_ | Bad of string
let err_jsont : err Jsont.t =
  Jsont.map ~kind:"err"
    ~dec:(fun s -> if s = "nf" then Not_found_ else Bad s)
    ~enc:(function Not_found_ -> "nf" | Bad s -> s) Jsont.string

let pair : (int * int) Jsont.t =
  Jsont.Object.map (fun a b -> (a, b))
  |> Jsont.Object.mem "a" Jsont.int ~enc:fst
  |> Jsont.Object.mem "b" Jsont.int ~enc:snd
  |> Jsont.Object.finish

let add : (int * int, int, err) cmd =
  cmd "math.add" ~arg:pair ~ok:Jsont.int ~err:err_jsont
let fail : (string, unit, err) cmd =
  cmd "fail" ~arg:Jsont.string ~ok:(Jsont.null ()) ~err:err_jsont
let ticked : int event = event "ticked" ~payload:Jsont.int

(* A fake webview: records everything, runs dispatch closures on a dedicated
   "GUI" thread to mimic main-thread marshaling. *)
module Fake = struct
  type t = {
    m : Mutex.t; c : Condition.t;
    returns : (string * int * string) Queue.t;
    evals : string Queue.t;
    mutable binds : (string * (string -> string -> unit)) list;
    mutable inits : string list;
    gui : (unit -> unit) Queue.t; mutable gui_stop : bool;
  }
  let make () = { m = Mutex.create (); c = Condition.create ();
    returns = Queue.create (); evals = Queue.create (); binds = []; inits = [];
    gui = Queue.create (); gui_stop = false }
  let init t s = t.inits <- s :: t.inits
  let bind t n f = t.binds <- (n, f) :: t.binds
  let locked t f = Mutex.lock t.m; let r = f () in Condition.broadcast t.c; Mutex.unlock t.m; r
  let return t id st r = locked t (fun () -> Queue.push (id, st, r) t.returns)
  let eval t s = locked t (fun () -> Queue.push s t.evals)
  let dispatch t f = locked t (fun () -> Queue.push f t.gui)
  let gui_loop t = Thread.create (fun () ->
    while not t.gui_stop do
      let job = locked t (fun () -> if Queue.is_empty t.gui then None else Some (Queue.pop t.gui)) in
      (match job with Some f -> f () | None -> Thread.delay 0.001)
    done) ()
  let await_return t =
    let rec go n = match locked t (fun () -> Queue.take_opt t.returns) with
      | Some r -> r | None -> if n = 0 then failwith "timeout" else (Thread.delay 0.005; go (n - 1)) in
    go 600
end

module H = Ipc_host.Host.Make (Fake)

let env_call ?origin ?capability id c a =
  let j = match encode_call ?origin ~id c a with Ok j -> j | Error e -> failwith e in
  let j = match j, capability with
    | Jsont.Object (members, meta), Some capability ->
        Jsont.Object (members @ [ Jsont.Json.mem (Jsont.Json.name "capability")
                                    (Jsont.Json.string capability) ], meta)
    | _, None -> j
    | _ -> failwith "expected object"
  in
  let s = Ipc_host.Host.json_string j in
  Ipc_host.Host.json_string (Jsont.Json.list [ Jsont.Json.string s ])

let capability w =
  let marker = "  var capability = \"" in
  let script = List.hd w.Fake.inits in
  let rec find i =
    if i + String.length marker > String.length script then failwith "missing bootstrap capability"
    else if String.sub script i (String.length marker) = marker then i + String.length marker
    else find (i + 1)
  in
  String.sub script (find 0) 64

let setup runner =
  let w = Fake.make () in
  let gui = Fake.gui_loop w in
  let h = H.create ~allowed_origins:[ "app://localhost" ] ~runner w in
  let handled = Atomic.make 0 in
  H.handle h add (fun (a, b) -> Atomic.incr handled; Ok (a + b));
  H.handle h fail (fun s -> if s = "nf" then Error Not_found_ else failwith "boom");
  let call = List.assoc "__ocaml_ipc_call" w.binds in
  (w, h, call, gui, capability w, handled)

let finish (w : Fake.t) h gui = H.close h; w.gui_stop <- true; Thread.join gui

let roundtrip runner () =
  let w, h, call, gui, capability, handled = setup runner in
  let origin = "app://localhost" in
  call "r1" (env_call ~origin ~capability 1 add (2, 3));
  let id, st, r = Fake.await_return w in
  Alcotest.(check (triple string int string)) "ok reply" ("r1", 0, {|{"id":1,"status":"ok","value":5}|}) (id, st, r);
  (* typed app error *)
  call "r2" (env_call ~origin ~capability 2 fail "nf");
  let _, _, r = Fake.await_return w in
  (match Jsont_bytesrw.decode_string Jsont.json r with
   | Ok j -> (match decode_reply fail j with
       | Ok (2, Error (App_error Not_found_)) -> ()
       | _ -> Alcotest.fail "expected app_err")
   | Error e -> Alcotest.fail e);
  (* handler exception -> proto_err *)
  call "r3" (env_call ~origin ~capability 3 fail "x");
  let _, _, r = Fake.await_return w in
  Alcotest.(check bool) "proto" true (String.length r > 0 && Str_find.contains r "proto_err");
  (* unknown origin *)
  call "r4" (env_call ~origin:"https://evil.test" ~capability 4 add (1, 1));
  let _, _, r = Fake.await_return w in
  Alcotest.(check bool) "origin" true (Str_find.contains r "origin not allowed");
  call "r5" (env_call ~origin 5 add (1, 1));
  let _, _, r = Fake.await_return w in
  Alcotest.(check bool) "forged origin without capability" true (Str_find.contains r "unauthorized");
  let wrong_capability =
    (if capability.[0] = '0' then "1" else "0") ^
    String.sub capability 1 (String.length capability - 1)
  in
  call "r6" (env_call ~origin ~capability:wrong_capability 6 add (1, 1));
  let _, _, r = Fake.await_return w in
  Alcotest.(check bool) "forged origin with wrong capability" true (Str_find.contains r "unauthorized");
  Alcotest.(check int) "only authorized request executed" 1 (Atomic.get handled);
  (* events *)
  H.emit h ticked 7;
  Thread.delay 0.05;
  Alcotest.(check (list string)) "event js" [ {|window.__ocaml_ipc_recv_event("ticked",7)|} ]
    (List.of_seq (Queue.to_seq w.evals));
  finish w h gui

let close_is_safe runner () =
  let w, h, _call, gui, _, _ = setup runner in
  H.close h;
  H.emit h ticked 1; (* no-op after close *)
  H.close h;
  w.gui_stop <- true; Thread.join gui;
  Alcotest.(check int) "no evals" 0 (Queue.length w.evals)

let configuration () =
  let w = Fake.make () in
  let runner = { Ipc_host.Runner.submit = (fun _ -> ()); shutdown = (fun () -> ()) } in
  let rejected f = match f () with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.fail "expected configuration rejection"
  in
  rejected (fun () -> H.create ~runner w);
  rejected (fun () -> H.create ~allowed_origins:[] ~runner w);
  rejected (fun () -> H.create ~allowed_origins:["null"] ~runner w);
  rejected (fun () -> H.create ~allowed_origins:["app://localhost"]
                 ~unsafe_allow_any_origin:true ~runner w);
  let first = H.create ~allowed_origins:["app://localhost"] ~runner w in
  let first_secret = capability w in
  let second = H.create ~allowed_origins:["app://localhost"] ~runner w in
  let second_secret = capability w in
  Alcotest.(check bool) "independent capabilities" true (first_secret <> second_secret);
  H.close first; H.close second;
  let unsafe = H.create ~unsafe_allow_any_origin:true ~runner w in
  H.close unsafe

let cross_view_replay () =
  let w1, h1, _, gui1, capability1, _ = setup (Runner_threads.create ()) in
  let w2, h2, call2, gui2, _, handled2 = setup (Runner_threads.create ()) in
  call2 "replay" (env_call ~origin:"app://localhost" ~capability:capability1 1 add (1, 1));
  let _, _, reply = Fake.await_return w2 in
  Alcotest.(check bool) "other view's capability rejected" true
    (Str_find.contains reply "unauthorized");
  Alcotest.(check int) "handler not executed" 0 (Atomic.get handled2);
  finish w1 h1 gui1;
  finish w2 h2 gui2

let () =
  Alcotest.run "ipc"
    [ ("configuration", [ Alcotest.test_case "fail closed" `Quick configuration;
                          Alcotest.test_case "cross-view replay" `Quick cross_view_replay ]);
      ("threads", [ Alcotest.test_case "roundtrip" `Quick (roundtrip (Runner_threads.create ()));
                    Alcotest.test_case "close" `Quick (close_is_safe (Runner_threads.create ())) ]);
      ("eio", [ Alcotest.test_case "roundtrip" `Quick (roundtrip (Runner_eio.create ()));
                Alcotest.test_case "close" `Quick (close_is_safe (Runner_eio.create ())) ]) ]
