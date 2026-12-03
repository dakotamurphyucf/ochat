open! Core
module Error = Protocol_error

val feature : string

module Choice : sig
  type effort =
    | No_reasoning
    | Minimal
    | Low
    | Medium
    | High
    | Extra_high
  [@@deriving compare, equal, sexp]

  type t [@@deriving compare, equal, sexp]

  (** An operator-declared model and optional explicit reasoning override.
      Omitting the override retains the selected settings. An explicit effort
      writes the complete reasoning setting, including its optional summary. *)
  val create : model:string -> ?effort:effort -> unit -> (t, Error.t) Result.t

  val model : t -> string
  val effort_of_string : string -> (effort, Error.t) Result.t
  val effort : t -> effort option
  val patch : t -> (Session_configuration.Patch.t, Error.t) Result.t

  (** Preserve the existing optional reasoning summary when materializing a
      candidate for a specific session. Unknown members cannot be projected. *)
  val retain_reasoning
    :  t
    -> settings:Inference.Request.Setting.t list
    -> (t, Error.t) Result.t
end

val maximum_choices : int

module Request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; generation : int
    ; revision : int64
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

type readiness =
  | Unknown
  | Configured
  | Action_required
  | Unavailable
[@@deriving equal, sexp]

type t = private
  { generation : int
  ; revision : int64
  ; choices : Choice.t list option
  ; readiness : readiness
  }
[@@deriving sexp]

(** [None] means the host has no applicable declaration or the attachment
    cannot edit configuration. [Some []] means none of the declared choices
    survived current host preparation. [Configured] describes credential
    metadata only. It does not attest a successful request. *)
val create
  :  generation:int
  -> revision:int64
  -> choices:Choice.t list option
  -> readiness:readiness
  -> (t, Error.t) Result.t

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) Result.t
