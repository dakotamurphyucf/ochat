(** Identity and status rows displayed from the inspector's verified observation. *)

val detail_rows
  :  resources:Ochat_desktop_ui.Resources.registered
  -> activity:string
  -> Conversation_details.t
  -> (Gpuio.Key.t * 'action Gpuio.View.t) list

val unavailable : string -> string -> 'action Gpuio.View.t
