(** Runs [Eio_main.run] on a background domain; each RPC becomes a fiber in
    a switch that is cancelled on shutdown. [with_env] gives handlers access
    to the Eio environment / switch (e.g. for networking). *)
exception Stop

let create ?(on_start = fun (_env : Eio_unix.Stdenv.base) (_sw : Eio.Switch.t) -> ())
    () : Ipc_host.Runner.t =
  let jobs : (unit -> unit) Eio.Stream.t = Eio.Stream.create max_int in
  let stopped, resolve_stop = Eio.Promise.create () in
  let domain =
    Domain.spawn (fun () ->
        Eio_main.run (fun env ->
            try
              Eio.Switch.run (fun sw ->
                  on_start env sw;
                  Eio.Fiber.fork_daemon ~sw (fun () ->
                      while true do
                        let job = Eio.Stream.take jobs in
                        Eio.Fiber.fork ~sw (fun () -> try job () with Stop -> raise Stop | _ -> ())
                      done;
                      `Stop_daemon);
                  Eio.Promise.await stopped;
                  Eio.Switch.fail sw Stop)
            with Stop -> ()))
  in
  let submit job = Eio.Stream.add jobs job in
  let shutdown () =
    Eio.Promise.resolve resolve_stop ();
    Domain.join domain
  in
  { submit; shutdown }
