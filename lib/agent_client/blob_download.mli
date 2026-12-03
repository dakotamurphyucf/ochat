open! Core

(** Streams one authenticated session blob through bounded [blob.read]
    requests, validating identity, byte length, and SHA-256 before success.
    [None] requests retained access under the current principal policy; [Some]
    requires that exact attachment to remain current. Neither grants execution. *)
val download
  :  connection:Connection.t
  -> session_id:Agent_protocol.Id.Session.t
  -> attachment_id:Agent_protocol.Id.Attachment.t option
  -> blob:Agent_protocol.Blob.Metadata.t
  -> output:_ Eio.Flow.sink
  -> (unit, Agent_protocol.Error.t) result

(** [install_atomic ~path ~download] streams into an exclusive sibling file,
    syncs it and replaces [path] only after [download] validates successfully.
    Remove the sibling on failure or cancellation; preserve an existing target.
    The callback must validate the complete byte length and digest before success.
    Propagate [Eio.Cancel.Cancelled] unchanged after cancellation-protected cleanup;
    convert other IO/callback exceptions to [Error].
    This guarantees atomic visibility, not directory durability after power loss. *)
val install_atomic
  :  path:_ Eio.Path.t
  -> download:(Eio.Flow.sink_ty Eio.Resource.t -> (unit, Agent_protocol.Error.t) result)
  -> unit Or_error.t

(** Stage and sync in the selected existing directory. [publish] must atomically
    rename the closed sibling [temporary] to [path] on success. A desktop caller
    can perform that rename under its current window and host approval. On
    rejection return [Error] without moving the file. The installer owns
    cleanup on rejection, exception or cancellation. *)
val install_atomic_guarded
  :  path:'a Eio.Path.t
  -> download:(Eio.Flow.sink_ty Eio.Resource.t -> (unit, Agent_protocol.Error.t) result)
  -> publish:(temporary:'a Eio.Path.t -> path:'a Eio.Path.t -> unit Or_error.t)
  -> unit Or_error.t
