(** An exclusive Studio client's authorized source discovery and reads.
    Call on the client's owning Eio domain. The caller owns the connection
    and checks that the selected runtime is still approved around each read. *)

module P = Agent_protocol
module A = P.Authoring
module Read = A.Source_read

type t

val create : Agent_client.Connection.t -> (t, P.Error.t) result

(** Use the same initialized physical client and its connection-local roots. *)
val authoring : t -> Agent_client.Authoring.t

val roots : t -> (Read.Root.t list, P.Error.t) result

val list_members
  :  t
  -> root:Read.Root.t
  -> directory:string option
  -> (string list, P.Error.t) result

module Source : sig
  (** Verified host source metadata and its exact bytes. No writable path,
      native editor handle or execution authority follows from the read. *)
  type t

  val metadata : t -> A.Source.t
  val contents : t -> string
end

val read_member : t -> root:Read.Root.t -> member:string -> (Source.t, P.Error.t) result

module Project : sig
  (** Discovered declarations are selection candidates. They do not expose
      project members or prove the host can prepare the selected graph. *)
  type t

  val name : t -> string
  val member : t -> string
  val entries : t -> string list
  val environments : t -> string list
  val entry_source : t -> entry:string -> string option
end

val read_project : t -> root:Read.Root.t -> member:string -> (Project.t, P.Error.t) result

module Capture : sig
  (** Inventory at one successfully opened context generation. Keep the
      returned contexts separate from the editor's independent drafts. *)
  type t

  val context : t -> A.Context.t
  val sources : t -> A.Source.t list

  val matches_selection
    :  t
    -> target:A.Context.Selection.target
    -> environment:string option
    -> bool
end

val open_project
  :  t
  -> Project.t
  -> dependency_roots:Read.Root.t list
  -> target:A.Context.Selection.target
  -> environment:string option
  -> (Capture.t, P.Error.t) result

val read_source : t -> Capture.t -> Chatml_source.Id.t -> (Source.t, P.Error.t) result
val close_capture : t -> Capture.t -> (unit, P.Error.t) result
