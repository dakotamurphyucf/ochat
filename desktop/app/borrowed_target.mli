module P = Agent_protocol

type subject =
  | New_session of
      { prompt : P.Prompt.t
      ; workspace : P.Workspace.t
      ; name : string option
      }
  | Retained of
      { expected : P.Session_lifecycle.Expected.t
      ; session : P.Session.t
      }

type t

(** Resolve the Library's seal against the immutable saved approval before
    opening a client or installing any Conversation state. *)
val create
  :  profile:Borrowed_host.Profile.t
  -> server_id:P.Id.Server.t
  -> principal_id:P.Id.Principal.t
  -> authentication_kind:string
  -> subject:subject
  -> (t, P.Error.t) result

val profile : t -> Borrowed_host.Profile.t
val reference : t -> P.Session_ref.t option

type choice =
  { selection : Ochat_desktop_session.Session_controller.Selection.t
  ; agent : string
  ; workspace : string
  }

val choice : t -> (choice, P.Error.t) result
