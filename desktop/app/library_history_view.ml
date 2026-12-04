open! Core
module P = Agent_protocol
module Pages = Library_pages

type filter =
  | All
  | Running
  | Needs_input
  | Archived
[@@deriving equal]

type group =
  | Sessions
  | Project of P.Id.Project.t
  | Collection of P.Id.Collection.t
[@@deriving equal]

type t =
  { authority : Library_service.Scope.identity
  ; filter : filter
  ; group : group
  ; workspace : P.Id.Workspace_definition.t option
  ; term : string
  ; sessions : Pages.position
  ; hits : Pages.position
  }

let create ~authority ~filter ~group ~workspace ~term ~sessions ~hits =
  { authority; filter; group; workspace; term; sessions; hits }
;;

let recheck (t : t) ~authority =
  if not (Library_service.Scope.matches_identity authority t.authority)
  then Error (P.Error.invalid_request "The original Library runtime or account changed.")
  else
    Library_service.Scope.read authority (fun connection ->
      let open Result.Let_syntax in
      let host_id = Library_service.Scope.server_id authority in
      let%bind workspace =
        match t.workspace with
        | None -> Ok None
        | Some expected ->
          let%bind row = Agent_client.Catalog.get_workspace connection expected in
          if P.Id.Workspace_definition.equal expected row.id
          then Ok (Some row)
          else Error (P.Error.invalid_request "The original Library workspace changed.")
      in
      let%map title =
        match t.group with
        | Sessions -> Ok "Sessions"
        | Project expected ->
          let%bind row =
            Agent_client.Admin.get_project connection { host_id; id = expected }
          in
          if P.Id.Project.equal expected row.id
          then Ok (P.Organization_group.Name.to_string row.name)
          else Error (P.Error.invalid_request "The original Library project changed.")
        | Collection expected ->
          let%bind row =
            Agent_client.Admin.get_collection connection { host_id; id = expected }
          in
          if P.Id.Collection.equal expected row.id
          then Ok (P.Organization_group.Name.to_string row.name)
          else Error (P.Error.invalid_request "The original Library collection changed.")
      in
      workspace, title)
;;
