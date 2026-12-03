(** An ordinary archived occurrence verified by the selected recovery reader.
    The caller keeps it tied to the live mount, authority and source revision. *)
type t

val read
  :  Agent_client.Recovery_windows.Selected.t
  -> cut_revision:int64
  -> Agent_protocol.Recovery_context_facts.Target.t
  -> (t, Agent_protocol.Error.t) result

(** This occupies the Conversation reading area while the composer and its
    original live reading position remain owned by the mounted conversation. *)
val render
  :  t option
  -> return:(unit -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action Gpuio.View.t
