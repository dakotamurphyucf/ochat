(** Display scope availability from the authenticated principal. The selected
    host still checks every operation and its target. *)

type session =
  | Read_and_write
  | Read_only
  | Read_and_control
  | Send_only
  | Create
  | Limited
  | Unavailable
[@@deriving equal]

type t =
  { session : session
  ; provider_view : bool
  }

val of_principal : Agent_protocol.Principal.t -> t
