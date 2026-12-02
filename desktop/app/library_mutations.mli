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
  | Rename_and_tag of P.Session_catalog.t * P.Session_metadata.Patch.t
  | Membership of P.Session_catalog.t * P.Session_organization.Patch.t
  | Archive of P.Session_catalog.t
  | Restore of P.Session_catalog.t
  | Resume of P.Session_catalog.t

type archive_path =
  | Attached
  | Retained

val archive_path : P.Session_catalog.t -> archive_path option
val execute : Authority.t -> clock:_ Eio.Time.clock -> request -> unit Authority.outcome
