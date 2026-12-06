open! Core
module P = Agent_protocol
module W = P.Instruction_control
module Package = Instruction_package
module Controls = Agent_client.Instruction_controls

type basis =
  { generation : int
  ; attachment : P.Id.Attachment.t
  ; selection_revision : int64 option
  }
[@@deriving equal]

type access =
  { basis : unit -> basis option
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; idle : unit -> bool
  ; changed : unit -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (Controls.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> (Controls.t -> (W.Receipt.t, P.Error.t) result)
      -> record:((W.Receipt.t, P.Error.t) result -> unit)
      -> apply:((unit, P.Error.t) result -> unit)
      -> unit
  }

(** Only the at-most-one original mutation and its exact idempotency key can
    outlive a native mount. No source preview or catalog observation lives here. *)
type owner

type t

val own : principal:P.Id.Principal.t -> reference:P.Session_ref.t -> owner
val has_receipt_custody : owner -> bool
val mount : owner -> t
val hide : t -> unit
val observe : t -> access -> unit

type disclosure =
  | Source
  | Captured
[@@deriving equal]

type card =
  { offered : Package.t
  ; selected : Package.t option
  ; captured : W.Capture.t option
  ; discovered : bool
  ; source_preview : W.Preview.t option
  ; captured_preview : W.Preview.t option
  }

type ready =
  { cards : card list
  ; roots : W.Root_id.t list
  ; selected_revision : int64
  ; skipped : int
  ; can_refresh : bool
  ; can_preview : bool
  ; can_capture : bool
  ; can_activate : bool
  ; can_remove : bool
  ; can_retry : bool
  ; guidance : string option
  ; issue : string option
  }

type presentation =
  | Checking
  | Unavailable of
      { message : string
      ; can_retry : bool
      }
  | Ready of ready

val present : t -> access -> presentation
val refresh : t -> access -> unit Bonsai.Effect.t
val discover_project : t -> access -> W.Root_id.t -> unit Bonsai.Effect.t
val capture : t -> access -> Package.t -> unit Bonsai.Effect.t

val disclose
  :  t
  -> access
  -> disclosure
  -> Package.t
  -> W.Member.t
  -> unit Bonsai.Effect.t

val activate : t -> access -> Package.t -> unit Bonsai.Effect.t
val remove : t -> access -> Package.t -> unit Bonsai.Effect.t
val retry : t -> access -> unit Bonsai.Effect.t
