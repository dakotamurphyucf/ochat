open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module M = Library_mutations
module Form_id : Unique_id.Id

type form

type page =
  | Manage of P.Session_catalog.t
  | Organize of M.group_kind * M.group option
  | Create_group of M.group_kind
  | Rename_group of M.group
  | Verify_delete of M.group
  | Confirm_archive of P.Session_catalog.t
  | Confirm_remove of Library_manage_runtime.removal
  | Confirm_restore of P.Session_catalog.t
  | Confirm_resume of P.Session_catalog.t

type t

val create
  :  browser:Library_browser.t
  -> owners:Desktop_manage_owners.t
  -> scope:Gpuio_eio.Scope.t
  -> clock:Eio_unix.Stdenv.base
  -> current:(unit -> bool)
  -> changed:(unit -> unit)
  -> on_removed:
       (authority:Library_service.Scope.t -> P.Session_lifecycle.Expected.t -> unit)
  -> t

val activate : t -> authority:Library_service.Scope.t -> page -> Workbench.action
val advance : t -> form -> page -> Workbench.action
val review_removal : t -> form -> Workbench.action
val dismiss : t -> Workbench.action
val hide : t -> unit
val fence : t -> unit
val presentation : t -> form option
val hidden_request : t -> bool
val can_show_request : t -> bool
val show_request : t -> Workbench.action
val id : form -> Form_id.t
val page : form -> page
val error : form -> P.Error.t option
val focus_row : t -> Library_service.Scope.t -> P.Id.Session.t option

type retention_action =
  | Archive
  | Remove
  | Restore
  | Resume
[@@deriving equal]

val return_to_retention : form -> retention_action option
val runtime : form -> Library_manage_runtime.t option
val pending : form -> bool
val can_confirm_removal : form -> Library_manage_runtime.removal -> bool
val working : form -> bool
val allows : form -> P.Scope.t -> bool
val supports : form -> string -> bool
val in_flight : t -> bool
val edit_epoch : form -> int
val initial_name : form -> string
val initial_tags : form -> string
val project : form -> P.Id.Project.t option
val collections : form -> P.Id.Collection.t list
val view_group : t -> form -> Library_browser.group -> title:string -> Workbench.action
val members : form -> P.Session_catalog.t Library_pages.state
val members_paging : form -> bool * bool * bool
val move_members : t -> form -> Library_pages.direction -> Workbench.action
val set_project : t -> form -> P.Id.Project.t option -> Workbench.action

val toggle_collection
  :  t
  -> form
  -> P.Id.Collection.t
  -> selected:bool
  -> Workbench.action

val submit : t -> form -> name:string -> tags:string -> Workbench.action
val edit_text : t -> form -> [ `Name | `Tags ] -> string -> Workbench.action
val save_details : t -> form -> name:string -> tags:string -> Workbench.action

(** Open a native Save dialog for the visible management form. A cancelled
    picker or retired view cannot publish the selected transcript. *)
val export : t -> form -> window:Gpuio_eio.App.Window.t -> Workbench.action

val exported : form -> bool
