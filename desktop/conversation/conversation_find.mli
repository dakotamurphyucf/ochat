(** Literal matching over ordinary, canonical, principal-projected Conversation
    text. A search result stores coordinates only. Its text must be resolved
    again from the exact authorized page before presentation. *)

module P = Agent_protocol

module Term : sig
  type t

  type error =
    | Empty
    | Too_long
    | Invalid_text

  (** Strip surrounding whitespace and Unicode-case-fold up to 256 UTF-8 bytes.
      Matches use literal scalar boundaries without normalizing the source. *)
  val create : string -> (t, error) result
end

type hit = private
  { anchor : P.History.Window_request.anchor
  ; part : int
  ; start_byte : int
  ; stop_byte : int
  }

type examined =
  { hits : hit list
  ; omitted : bool
  }

(** One hit per matching message, newest entry first. [omitted] reports
    searchable content that the bounded page could not supply. *)
val examine : Term.t -> Agent_client.Session_handle.history_page -> examined

type fragment = private
  { before : string
  ; matched : string
  ; after : string
  ; clipped_before : bool
  ; clipped_after : bool
  }

(** Check the precise generation, entry ID, content revision, part and literal
    range again. Return a bounded excerpt of the newly verified part. *)
val resolve : Term.t -> hit -> Agent_client.Session_handle.history_page -> fragment option
