(** Synchronous access to the current user's system credential store.

    Operations can block and may prompt to unlock a keyring; do not call them
    on a GUI thread. Identifiers are namespaced by this library. Secrets are
    arbitrary bytes, limited to 2560 bytes for portability. OCaml values are
    not automatically erased from memory. *)

(** Store or replace a secret. *)
val set : service:string -> account:string -> bytes -> unit

(** Retrieve a secret, or [None] if no matching entry exists. *)
val get : service:string -> account:string -> bytes option

(** Delete a matching entry. Deleting a missing entry succeeds. *)
val delete : service:string -> account:string -> unit

(** Empty identifiers, identifiers longer than 512 bytes, and secrets longer
    than 2560 bytes raise [Invalid_argument]. Store failures raise [Failure]. *)
