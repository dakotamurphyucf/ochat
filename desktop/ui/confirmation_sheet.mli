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

(** Quiet header dismiss control shared by native modal forms. *)
val close_control
  :  ?library_appearance:Library_appearance.t
  -> ?focus:Gpuio.Button.Focus.t
  -> Resources.registered
  -> label:string
  -> on_press:(unit -> 'action)
  -> 'action Gpuio.View.t

type appearance =
  | Standard
  | Host_access
  | Compact_decision
  | Permanent_removal of Resources.registered

(** The same native modal with a structured body and optional decorative
    leading view. The caller supplies the desired panel width in points.
    [standard] uses an ordinary dialog for entry forms with an initial field.
    [Host_access] applies the shared treatment for Runtime hosts and provider forms.
    [Compact_decision] keeps a short action’s title and consequence together above
    a single footer divider. [Permanent_removal] uses the destructive
    Library decision's themed header and the same Cancel-first controls.
    [body_max_height] limits scrolling to the body and keeps the actions visible.
    [promote_cancel] highlights the safe action at the trailing edge and keeps
    it first in native focus order. [focus_cancel] keeps standard action styling
    and focuses Cancel ahead of body actions in an alert. [cancel_enabled]
    controls button admission. The caller also guards [cancel] when Escape
    should leave an active decision onscreen. *)
val create_with_content
  :  key:Gpuio.Key.t
  -> title:string
  -> ?standard:bool
  -> ?appearance:appearance
  -> ?library_appearance:Library_appearance.t
  -> ?leading:'action Gpuio.View.t
  -> ?consequence:string
  -> ?subtitle:string
  -> ?identity:'action Gpuio.View.t
  -> ?close:Resources.registered * string
  -> ?body_max_height:float
  -> width:float
  -> content:'action Gpuio.View.t
  -> ?secondary_action:'action Gpuio.View.t
  -> ?cancel_label:string
  -> ?cancel_enabled:bool
  -> ?promote_cancel:bool
  -> ?focus_cancel:bool
  -> cancel:(unit -> 'action)
  -> confirm_label:string
  -> confirm:(unit -> 'action)
  -> confirm_enabled:bool
  -> destructive:bool
  -> compact:bool
  -> unit
  -> 'action Gpuio.View.t
