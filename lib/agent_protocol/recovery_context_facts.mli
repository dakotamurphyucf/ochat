(** Bounded facts about the exact current generation of a selected session.
    These observations confer no authority to read historical contents. *)
open! Core

val feature : string
val method_name : string
val max_envelope_bytes : int

type t = private
  { session : Session_ref.t
  ; generation : int
  }

val create : Session_ref.t -> generation:int -> (t, Protocol_error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result

module Target : sig
  (** Exact last included ordinary canonical message. [excerpt] admits a
      bounded ordinary text read at the first nonempty text part, if one exists. *)
  type t = private
    { citation : Recovery_window.Citation.t
    ; ordinal : int
    ; excerpt : Recovery_text_range.t option
    }

  val create
    :  Recovery_window.Citation.t
    -> ordinal:int
    -> excerpt:Recovery_text_range.t option
    -> (t, Protocol_error.t) result
end

module Reply : sig
  type request := t

  type current =
    { basis : Recovery_rollover_control.Basis.t
    ; message_count : int option
    }

  type previous =
    { scope : Recovery_window.Scope.t
    ; expired : bool
    ; message_count : int option
    }

  type commit =
    { receipt : Recovery_rollover_control.Receipt.t
    ; target : Target.t option
    }

  type view =
    | Unavailable
    | Available of
        { current : current
        ; previous : previous option
        ; commit : commit option
        }

  type t = private
    { request : request
    ; view : view
    }

  val create : request -> view -> (t, Protocol_error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:request -> (unit, Protocol_error.t) result
end
