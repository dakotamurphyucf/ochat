type t

(** Use the fixture's own workspace as the only report and tool marker root. *)
val create : root:Eio.Fs.dir_ty Eio.Path.t -> t

val profile : Agent_server.Config.Permission_profile.t
val prompt_source : string
val history_receipts : int -> string list
val hold : int -> bool
val tool_approval : t -> string -> string option

(** Borrow the owned daemon's registry for immutable observations of the same
    actors that serve the native session. The existing listener owns its lifetime. *)
val observe : t -> Agent_server.Daemon.t -> unit

(** [read-offer] observes the exact pending offer and its parent operation.
    [read-terminal] exports the corresponding committed events after app exit. *)
val control : t -> string -> unit

(** Export the single named authoring session and its durable terminal events. *)
val write_authoring_terminal : t -> display_name:string -> unit

val library_control : t -> clock:float Eio.Time.clock_ty Eio.Time.clock -> string -> unit
