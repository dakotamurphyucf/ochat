open! Core
module P = Agent_protocol

val tags : P.Session.t -> string

(** Empty-valued, comma-free label keys are editable tags. A valued label or an
    existing key that cannot round-trip the tag field keeps its exact value. *)
val metadata
  :  P.Session.t
  -> name:string
  -> tags:string
  -> (P.Session_metadata.Patch.t option, P.Error.t) Result.t

(** Diff the proposed memberships against the observed effective memberships.
    Hidden historical IDs are never replaced by a label from a different group. *)
val organization
  :  P.Session_organization.Values.t
  -> project:P.Id.Project.t option
  -> collections:P.Id.Collection.t list
  -> (P.Session_organization.Patch.t option, P.Error.t) Result.t
