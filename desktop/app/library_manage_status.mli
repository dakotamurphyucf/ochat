open! Core
module P = Agent_protocol

type connection =
  | Checking
  | Attached
  | Read_only
  | Detached
  | Disconnected
  | Unavailable

type action =
  | Attach
  | Detach
  | Start
  | Stop
  | Check_receipt
  | Reload

type presentation =
  { row : P.Session_catalog.t
  ; connection : connection
  ; busy : bool
  ; editable : bool
  ; can_organize : bool
  ; browse_only : bool
  ; saved : bool
  ; actions : action list
  ; error : P.Error.t option
  }

type live =
  { session : P.Session.t
  ; mode : P.Session.attachment_mode
  ; pending : bool
  ; fenced : bool
  ; owns_work : bool
  }

type access =
  { edit : bool
  ; organize : bool
  ; stop : bool
  }

val writable : P.Session.attachment_mode -> bool
val idle : P.Session.t -> bool

val show
  :  observed:P.Session_catalog.t
  -> live:live option
  -> unavailable:bool
  -> checking:bool
  -> disconnected:bool
  -> access:access
  -> pending:bool
  -> busy:bool
  -> saved:bool
  -> error:P.Error.t option
  -> presentation
