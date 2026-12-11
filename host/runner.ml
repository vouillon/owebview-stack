(** A runner executes RPC handlers away from the GUI thread. *)
type t = {
  submit : (unit -> unit) -> unit;
      (** Schedule a job. May be called from the GUI thread; must not block. *)
  shutdown : unit -> unit;
      (** Cancel outstanding work and wait (bounded) for workers to finish. *)
}
