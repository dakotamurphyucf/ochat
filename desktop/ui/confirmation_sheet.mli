(** A modal with safe initial focus. The caller owns the actual decision and
    removes this view to close it. Escape requests the same action as Cancel. *)
val create
  :  key:Gpuio.Key.t
  -> title:string
  -> description:string
  -> cancel:(unit -> 'action)
  -> confirm_label:string
  -> confirm:(unit -> 'action)
  -> confirm_enabled:bool
  -> destructive:bool
  -> compact:bool
  -> 'action Gpuio.View.t
