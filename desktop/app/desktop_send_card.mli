open Ochat_desktop_ui

(** One verified delivery receipt in the Recovery inspector. Each action belongs
    to this specific request. Attempted content is kept verbatim. *)
val view
  :  title:string
  -> host:string
  -> request:string option
  -> text:string
  -> expanded:bool
  -> toggle:(unit -> Workbench.action)
  -> actions:(string * (unit -> Workbench.action)) list
  -> Workbench.action Gpuio.View.t
