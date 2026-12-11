(** Bounded pool of system threads running synchronous handlers. *)
let create ?(workers = 4) () : Ipc_host.Runner.t =
  let m = Mutex.create () and c = Condition.create () in
  let q : (unit -> unit) Queue.t = Queue.create () in
  let stopping = ref false in
  let worker () =
    let rec loop () =
      Mutex.lock m;
      while Queue.is_empty q && not !stopping do Condition.wait c m done;
      if !stopping then Mutex.unlock m
      else begin
        let job = Queue.pop q in
        Mutex.unlock m;
        (try job () with _ -> ());
        loop ()
      end
    in
    loop ()
  in
  let threads = List.init workers (fun _ -> Thread.create worker ()) in
  let submit job =
    Mutex.lock m;
    if not !stopping then (Queue.push job q; Condition.signal c);
    Mutex.unlock m
  in
  let shutdown () =
    Mutex.lock m;
    stopping := true;
    Queue.clear q;
    Condition.broadcast c;
    Mutex.unlock m;
    List.iter Thread.join threads
  in
  { submit; shutdown }
