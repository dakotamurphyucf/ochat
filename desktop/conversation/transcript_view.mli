(** Bounded presentation of an already-authorized history window and, on the
    canonical tail, the projection's supplementary live observations. *)

type body =
  | Text of string
  | Unavailable of string

type tool_status =
  | Awaiting_result
  | Running
  | Result_received
  | Returned
  | Failed
  | Cancelled
  | Outcome_unavailable

type tool =
  { name : string
  ; arguments : string option
  ; results : body list
  ; status : tool_status
  }

type content =
  | Message of
      { author : History_entry.Payload.Role.t
      ; parts : body list
      ; edited : bool
      ; incomplete : bool
      }
  | Tool of tool
  | Notice of string

type row =
  { key : string
  ; content : content
  }

val history_key : Agent_protocol.History.Id.t -> string

(** Canonical plain user text that fits the native composer, including a visible
    projection when every part is text. Redacted, oversized and mixed content
    cannot be copied as a complete turn. *)
val saved_user_text : Agent_protocol.Public.History.t -> string option

val rows
  :  Agent_protocol.Public.History.Window.t
  -> live:Agent_client.Live_projection.t option
  -> row list
