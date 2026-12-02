open! Core
module P = Agent_protocol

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

let of_principal principal =
  let has = P.Principal.has_scope principal in
  let controls =
    List.exists
      [ P.Scope.Own_sessions; Answer_approvals; Stop_sessions; Delete_sessions ]
      ~f:has
  in
  let session =
    match has View_session_transcript, has Send_messages with
    | true, true -> Read_and_write
    | true, false when controls || has Create_sessions -> Read_and_control
    | true, false -> Read_only
    | false, true -> Send_only
    | false, false when has Create_sessions -> Create
    | false, false when controls -> Limited
    | false, false -> Unavailable
  in
  { session; provider_view = has Provider_view }
;;
