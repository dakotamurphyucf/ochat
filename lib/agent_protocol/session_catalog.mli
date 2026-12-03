(** Catalog projection: archive state is registry-owned, and active ownership
    is evaluated at query time. Neither field is persisted in Session.t. Missing
    legacy wire fields decode to [false]/[None], never to creator ownership. *)
type t =
  { session : Session.t
  ; active_owner_principal_id : Id.Principal.t option
  ; archived : bool
  ; lifecycle_revision : Session_lifecycle.Revision.t
  ; admission : Session_lifecycle.Result.Admission.t
  ; effective_organization : Session_organization.Values.t
  }
[@@deriving sexp]

(** Bind the original catalog row revisions to the verified server that supplied
    them. Refreshing the row before building this witness loses the selection. *)
val lifecycle_expected
  :  t
  -> server_id:Id.Server.t
  -> (Session_lifecycle.Expected.t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
