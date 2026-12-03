(** Operator-facing terminal outcomes. Exception text and unstructured host
    details are not display data. *)
type t =
  { title : string
  ; detail : string
  ; tone : Ochat_desktop_ui.Desktop_theme.tone
  }

val of_operation : Agent_protocol.Operation.t -> t option
