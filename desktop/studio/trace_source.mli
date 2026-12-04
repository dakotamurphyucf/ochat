(** Bounded evidence of one independently authorized captured location. *)

module Protocol = Agent_protocol
module Wire = Protocol.Developer_trace_wire
module Capture = Studio_testing.Run_capture

module Line_endings : sig
  type t =
    | No_breaks
    | Lf
    | Cr_lf
    | Cr
    | Mixed
end

type t

(** Read exact immutable bytes under the original saved or authorized rebound
    capture. Reject a mismatched ID, digest, byte range or coordinate. Retain
    only the bounded excerpt necessary to display the selected site. *)
val read
  :  Capture.t
  -> connection:Agent_client.Connection.t
  -> Wire.Location.t
  -> (t, Protocol.Error.t) result

val location : t -> Wire.Location.t
val excerpt : t -> string
val start_in_excerpt : t -> int
val end_in_excerpt : t -> int
val line_endings : t -> Line_endings.t

(** Reidentify a range only after the caller verifies the captured member's
    working-copy provenance. The supplied immutable source must match the
    original trace ID, digest, coordinates and UTF-8/CRLF boundaries. *)
val working_location
  :  Chatml_source.t
  -> Wire.Location.t
  -> destination:Chatml_source.Id.t
  -> Chatml_source.Location.t option
