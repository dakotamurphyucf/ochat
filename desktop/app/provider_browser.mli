(** Launch an explicitly chosen live browser challenge through the native
    workspace. The ephemeral URI never becomes an argument to a child process. *)
val open_uri : Uri.t -> bool
