(** Browser side: typed calls and event subscriptions over the bridge that
    [Ipc_host.Bootstrap] installs as [window.__ocaml_ipc]. *)
open Fut.Syntax

let bridge () = Jv.get Jv.global "__ocaml_ipc"

let call (c : (_, _, _) Ipc.cmd) a : (_, _ Ipc.error) result Fut.t =
  match Jsont_brr.encode_jv c.arg a with
  | Error e -> Fut.return (Error (Ipc.Proto_error (Jstr.to_string (Jv.Error.message e))))
  | Ok arg ->
      let p = Jv.call (bridge ()) "call" [| Jv.of_string c.name; arg |] in
      let* r = Fut.of_promise ~ok:Fun.id p in
      Fut.return
        (match r with
         | Error e -> Error (Ipc.Proto_error (Jstr.to_string (Jv.Error.message e)))
         | Ok jv -> (
             match Jsont_brr.decode_jv Jsont.json jv with
             | Error e -> Error (Ipc.Proto_error (Jstr.to_string (Jv.Error.message e)))
             | Ok j -> (
                 match Ipc.decode_reply c j with
                 | Ok (_, r) -> r
                 | Error m -> Error (Ipc.Proto_error m))))

(** [on ev f] subscribes; the returned function unsubscribes. *)
let on (ev : _ Ipc.event) f =
  let h = Jv.callback ~arity:1 (fun payload ->
      match Jsont_brr.decode_jv ev.payload payload with
      | Ok v -> f v | Error _ -> ()) in
  let unsub = Jv.call (bridge ()) "on" [| Jv.of_string ev.ev_name; h |] in
  fun () -> ignore (Jv.apply unsub [||])
