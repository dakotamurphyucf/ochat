(** Exact links published by the owning Testing and REPL services. The display
    identifiers and capture summaries do not confer trace or source access. *)

module Protocol = Agent_protocol
module Wire = Protocol.Developer_trace_wire
module Capture = Studio_testing.Run_capture

type kind =
  | Check
  | Fixture
  | Live
  | Statement
  | Task
[@@deriving equal]

type outcome =
  | Pending
  | Passed
  | Failed
  | Cancelled
  | Interrupted
[@@deriving equal]

type t

val testing : Studio_testing.Testing_service.t -> t list
val repl : Studio_repl.Repl_service.t -> t list
val command_locator : Studio_testing.Testing_service.Receipt_link.t -> Wire.Locator.t
val matches_testing_link : t -> Studio_testing.Testing_service.Receipt_link.t -> bool
val locator : t -> Wire.Locator.t
val kind : t -> kind
val outcome : t -> outcome
val capture : t -> Capture.Summary.t
val label : t -> string
val equal : t -> t -> bool
val allows : t -> Protocol.Initialize.Response.t -> bool

(** Compare available authenticated producer evidence before accepting the
    first page. Every further page must preserve the first accepted Header. *)
val matches_header : t -> Wire.Header.t -> bool
