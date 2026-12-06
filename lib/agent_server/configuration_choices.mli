open! Core
module Choice = Agent_protocol.Session_configuration_options.Choice

type declaration =
  { adapter : string
  ; profile : string
  ; choices : Choice.t list
  }
[@@deriving compare, equal, sexp]

(** Bounded, unique trusted declarations. Adapter and profile select the
    session's actual captured logical target and are never returned to clients. *)
type t [@@deriving compare, equal, sexp]

val create : declaration list -> (t, string) Result.t
val find : t -> Inference.Request.Target.t -> Choice.t list option
