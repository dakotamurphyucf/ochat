open! Core
module P = Agent_protocol
module Authority = Library_service.Scope

type group_kind =
  | Project
  | Collection

type group =
  | Project_row of P.Organization_group.Project.t
  | Collection_row of P.Organization_group.Collection.t

type request =
  | Create_group of group_kind * P.Organization_group.Name.t
  | Rename_group of group * P.Organization_group.Name.t
  | Delete_group of group
  | Archive of P.Session_catalog.t
  | Restore of P.Session_catalog.t
  | Resume of P.Session_catalog.t

type archive_path =
  | Attached
  | Retained

val archive_path : P.Session_catalog.t -> archive_path option

(** Run the exact indexed deletion without constructing a runtime or attachment. *)
val delete_retained
  :  Authority.t
  -> P.Session_lifecycle.Expected.t
  -> policy:P.Session.Delete_request.policy
  -> unit Authority.outcome

val execute : Authority.t -> request -> unit Authority.outcome
