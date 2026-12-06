open! Core
module Commands = Agent_client.Session_commands

(** Transient presentation for one mounted composer. The editor remains the
    owner of text, selection, composition and Undo. *)
type t

type direction =
  | Previous
  | Next

type menu =
  { rows : Commands.Row.t list
  ; selected : Commands.Id.t option
  ; error : string option
  ; scroll_serial : int64
  }

val create : changed:(unit -> unit) -> t
val is_command_line : string -> bool
val show : t -> unit
val dismiss : t -> text:string -> unit
val menu : t -> Commands.Context.t -> text:string -> menu option
val move : t -> menu -> direction -> unit
val reject : t -> string -> unit
val changed : t -> text:string -> unit
