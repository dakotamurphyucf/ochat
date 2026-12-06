(** App-owned, Eio-domain trace and excerpt reader. An immutable snapshot
    serves the retained Studio panel. Commands yield through the typed host
    clients and apply only to the current physical endpoint and selection. *)

module Protocol = Agent_protocol
module Wire = Protocol.Developer_trace_wire
module Capture = Studio_testing.Run_capture

module Page : sig
  type t

  val events : t -> Wire.Event.t list
  val number : t -> int
  val previous : t -> bool
  val next : t -> bool
  val incomplete : t -> bool
  val terminal : t -> Wire.Terminal.t option
  val dropped : t -> Wire.Page.drop option
  val omitted_sites : t -> int
end

module Source : sig
  (** A typed workspace navigation intent. An editor reader compares its
      exact source ID, digest and current document revision and reveals the
      location under that same revision guard. A changed or missing working
      copy returns [Historical] and the panel opens captured source. *)
  type reveal =
    | Revealed
    | Historical

  type t =
    | Closed
    | Reading
    | Authorized of Trace_source.t
    | Historical_excerpt of Trace_source.t
    | Expired
    | Unavailable
    | Denied
    | Failed of Protocol.Error.t
end

module Snapshot : sig
  type status =
    | No_receipt
    | Offline
    | Unauthorized
    | Unsupported
    | Reading
    | No_recording
    | Expired
    | Unavailable
    | Failed of Protocol.Error.t
    | Page of Page.t

  type t

  val receipts : t -> Trace_receipt.t list
  val selected : t -> Trace_receipt.t option
  val status : t -> status
  val source : t -> Source.t
  val busy : t -> bool
end

type t

module Route : sig
  type t

  val create
    :  Agent_client.Connection.t
    -> current:(unit -> bool)
    -> verify:(unit -> (unit, Protocol.Error.t) result)
    -> resolve_capture:(unit -> (Capture.t, Protocol.Error.t) result)
    -> t
end

(** A window can read producer receipts from different authorized Studio roles.
    Each chosen receipt uses its own existing physical connection. Looking up
    a route does no I/O, and an old page is withheld when that route retires. *)
val create_routed : route:(Trace_receipt.t -> Route.t option) -> t

(** The workspace resolves a known capture using its own retained history or
    explicitly rebinds a published immutable capture on the supplied endpoint.
    A resolution must return the original capture identity. *)
val create
  :  Agent_client.Connection.t
  -> resolve_capture:
       (connection:Agent_client.Connection.t
        -> Trace_receipt.t
        -> (Capture.t, Protocol.Error.t) result)
  -> (t, Protocol.Error.t) result

val snapshot : t -> Snapshot.t
val await_after : t -> Snapshot.t -> unit

(** Replace the bounded producer links and withdraw any removed selection.
    Selecting a link captures its authority and starts a fresh first page. *)
val set_receipts : t -> ?select:Trace_receipt.t -> Trace_receipt.t list -> unit

val select : t -> Wire.Locator.t -> unit
val select_receipt : t -> Trace_receipt.t -> unit
val active : t -> bool
val activate : t -> unit

(** Withdraw routed pages and source authority, retaining the exact desired
    receipt for explicit reopening. Receipt updates while hidden do no I/O. *)
val deactivate : t -> unit

val previous : t -> unit
val next : t -> unit
val resume : t -> unit

(** Request the exact visible event site by its authoritative sequence. *)
val open_source : t -> sequence:int64 -> (Trace_receipt.t * Trace_source.t) option

(** Check this before dispatching the workspace's guarded native navigation.
    Neither a receipt nor an excerpt may reveal after the page changes. *)
val can_reveal : t -> Trace_source.t -> bool

(** Retain the exact source read's authorization for deferred native focus
    after [finish_source] closes the projection. A changed receipt, page,
    authority or activation invalidates the guard. *)
val navigation_guard : t -> Trace_source.t -> (unit -> bool) option

val finish_source : t -> Trace_source.t -> Source.reveal -> unit
val dismiss_source : t -> unit
val disconnected : t -> connection:Agent_client.Connection.t -> unit

(** Withdraw old projections synchronously. Only a new, same-origin
    initialized connection can restore the original receipt by fresh reads. *)
val reconnect : t -> Agent_client.Connection.t -> (unit, Protocol.Error.t) result
