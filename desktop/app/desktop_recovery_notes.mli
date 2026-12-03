open! Core
module P = Agent_protocol
module Share = P.Recovery_note_share_control
module Delivery = P.Recovery_note_delivery_control
module Read = P.Recovery_note_read
module Client = Agent_client.Recovery_windows.Selected

type basis =
  { source : Share.Source.t
  ; permissions : Client.note_access
  }

type access =
  { basis : unit -> basis option
  ; visible : unit -> bool
  ; changed : unit -> unit
  ; now : unit -> Mtime.t
  ; after : float -> (unit -> unit) -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (Client.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> (Client.t -> (Share.Receipt.t, P.Error.t) result)
      -> record:((Share.Receipt.t, P.Error.t) result -> unit)
      -> apply:((unit, P.Error.t) result -> unit)
      -> unit
  }

(** The original request metadata and key may outlive the mount. *)
type owner

type t

val own : unit -> owner
val has_receipt : owner -> bool
val mount : owner -> t
val hide : t -> unit
val observe : t -> access -> unit

type disclosure = Desktop_recovery_note_disclosure.selection =
  | Owned of Share.Selection.t
  | Received of Share.Reference.t
[@@deriving equal]

type body = Desktop_recovery_note_disclosure.body =
  | Closed
  | Opening of disclosure
  | Open of disclosure * string

type notes =
  { catalog_revision : int64 option
  ; owned : Read.Metadata.t list
  ; issued : Delivery.Issued.t list
  ; received : Delivery.Received.t list
  ; can_read_shared : bool
  ; can_manage : bool
  ; body : body
  ; message : string option
  ; management_available : bool
  ; checking_receipt : bool
  ; uncertain : bool
  }

type presentation =
  | Checking
  | Unavailable of string
  | Notes of notes

val present : t -> access -> presentation
val refresh : t -> access -> unit Bonsai.Effect.t
val disclose : t -> access -> disclosure -> unit Bonsai.Effect.t
val close_body : t -> access -> unit Bonsai.Effect.t

type duration =
  | One_hour
  | One_day
[@@deriving equal, enumerate]

type form

type sharing =
  { note : Read.Metadata.t
  ; expected : Share.Basis.t
  ; choices : P.Session_catalog.t list
  ; recipient : P.Session_catalog.t option
  ; confirmed : Delivery.Recipient.t option
  ; duration : duration
  ; has_next : bool
  ; has_previous : bool
  }

type dialog =
  | Sharing of sharing
  | Revoking of
      { issued : Delivery.Issued.t
      ; recipient_name : string option
      }

type review =
  { dialog : dialog
  ; busy : bool
  ; message : string option
  ; can_submit : bool
  }

val form : t -> access -> form option
val form_id : form -> int
val review : form -> review
val open_share : t -> access -> Read.Metadata.t -> unit Bonsai.Effect.t
val open_revoke : t -> access -> Delivery.Issued.t -> unit Bonsai.Effect.t
val choose : t -> access -> form -> P.Session_catalog.t -> unit Bonsai.Effect.t
val page : t -> access -> form -> [ `Next | `Previous ] -> unit Bonsai.Effect.t
val duration : t -> access -> form -> duration -> unit Bonsai.Effect.t
val dismiss : t -> access -> form -> unit Bonsai.Effect.t
val submit : t -> access -> form -> unit Bonsai.Effect.t
val check_receipt : t -> access -> unit Bonsai.Effect.t
