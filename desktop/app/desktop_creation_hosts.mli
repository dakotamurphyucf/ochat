(** Host choices for one New Session form. Named choices use the existing
    approved catalog peers. An option is retired with its exact origin. *)

type catalog =
  { scope : Library_service.Scope.t
  ; profile : Library_hosts.Profile.t option
  ; current : unit -> bool
  ; initial_workspace : Library_chooser.initial_workspace
  }

type t

(** Both admission checks use the same required creation grants. The principal
    check is for the already-open embedded runtime or actual mutation owner. *)
val eligible_principal : Agent_protocol.Principal.t -> bool

val eligible : Library_service.Scope.t -> bool

val create
  :  revision:int
  -> current:(unit -> bool)
  -> workspace:Agent_protocol.Id.Workspace_definition.t option
  -> embedded:Library_service.Scope.t option
  -> peers:Library_read_peers.t
  -> initial:catalog option
  -> t

val selected : t -> catalog option

(** Change to an offered, still-current host. Merely selecting never opens a
    connection or issues a session command. *)
val select : t -> Gpuio.Choice.Id.t -> catalog option

val config : t -> busy:bool -> Gpuio.Choice.Config.t
val notice : t -> string option
