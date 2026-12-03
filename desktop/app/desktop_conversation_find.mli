(** Mount-owned, latest-only Find for one verified Conversation. Uses the
    existing bounded selected-history reads. Keeps one page of coordinates
    and the currently materialized hit, without caching other transcript
    pages. Calls and delivery run on the application domain. *)

module P = Agent_protocol
module Find = Ochat_desktop_conversation.Conversation_find

type page = Agent_client.Session_handle.history_page
type read = P.History.Window_request.subscribed_position -> (page, P.Error.t) result

type access =
  { projection : unit -> Agent_client.Projection.t option
  ; request :
      'a.
      still_current:(unit -> bool)
      -> (read -> ('a, P.Error.t) result)
      -> deliver:(('a, P.Error.t) result -> unit)
      -> unit
  ; reveal : P.History.Id.t -> unit
  ; begin_reading_find : unit -> unit
  ; restore_reading : unit -> unit
  ; end_reading_find : unit -> unit
  ; focus_composer : unit -> unit
  ; changed : unit -> unit
  }

type t

val create : unit -> t
val discard : t -> unit
val observe : t -> access -> unit
val available : access -> bool
val is_open : t -> bool
val focus_return : t -> int
val opening : t -> int option
val open_ : t -> access -> ?return_to_composer:bool -> unit -> unit Bonsai.Effect.t
val input : t -> string
val close : t -> access -> unit Bonsai.Effect.t
val change : t -> access -> string -> unit Bonsai.Effect.t
val submit : t -> access -> string -> unit Bonsai.Effect.t
val next : t -> access -> unit Bonsai.Effect.t

type location = private
  { page : page
  ; hit : Find.hit
  ; fragment : Find.fragment
  }

type status =
  | Empty
  | Invalid of string
  | Finding
  | Results of
      { count : int
      ; partial : bool
      ; omitted : bool
      ; can_advance : bool
      }
  | Stale
  | Unavailable

val status : t -> status
val location : t -> access -> location option
