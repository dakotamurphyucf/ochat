(** The single console's exact service ownership across Studio selection changes. *)

module Repl = Studio_repl.Repl_service
module Capture = Studio_testing.Run_capture
module Scope = Gpuio_eio.Scope
module Error = Agent_protocol.Error

type binding =
  { scope : Scope.t
  ; host_name : string
  ; services : Studio_host_services.t
  ; current : unit -> bool
  ; verify : unit -> (unit, Error.t) result
  }

type origin =
  { resolve : unit -> binding option
  ; permits_offline_view : unit -> bool
  ; host_name : string
  ; can_reconnect : unit -> bool
  ; reconnect : unit -> unit Bonsai.Effect.t
  }

type trace_capture =
  { trace_run : Capture.t
  ; working_copy : (int * Studio_workspace_files.Workspace_saved_capture.t) option
  }

type selection =
  { binding : binding
  ; origin : origin
  ; capture : Capture.t option
  ; capture_reason : string
  ; verify_capture : unit -> (unit, Error.t) result
  ; trace_source : Agent_client.Connection.t -> trace_capture option
  }

module Access : sig
  module Service = Repl

  type t = private
    { scope : Scope.t
    ; connection : Agent_client.Connection.t
    ; service : Service.t
    ; host_name : string
    ; capture : Capture.t option
    ; capture_reason : string
    ; current : unit -> bool
    ; verify : unit -> (unit, Error.t) result
    ; verify_capture : unit -> (unit, Error.t) result
    ; dispatch :
        admit:(unit -> bool)
        -> Service.Action.t
        -> (Service.acknowledgement, Error.t) result
    }

  val perform
    :  ?admit:(unit -> bool)
    -> t
    -> Service.Action.t
    -> (Service.acknowledgement, Error.t) result
end

type t

val create : unit -> t
val can_reconnect : t -> bool option
val reconnect : t -> unit Bonsai.Effect.t option

(** Local read-only projection for an authorized original console after an
    ordinary disconnect. No action or fresh grant is exposed here. *)
val offline_view : t -> (Repl.t * string) option

(** The capture retained at Create admission, resolved on the current
    original binding. Source selection does not replace this closure. *)
val original_trace : t -> Access.t -> trace_capture option

(** Use a live console's original endpoint for existing actions. New Create
    requires the current exact capture and reserves ownership on admission. *)
val access : t -> selected:(selection, string) result -> (Access.t, string) result
