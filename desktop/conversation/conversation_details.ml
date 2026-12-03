open! Core
module P = Agent_protocol
module Projection = Agent_client.Projection
module State = Ochat_desktop_session.Session_controller.State

module Access = struct
  type t =
    | Owner
    | Writer
    | Reader
  [@@deriving equal]

  let of_mode : P.Session.attachment_mode -> t = function
    | Owner_read_write -> Owner
    | Read_write -> Writer
    | Read_only -> Reader
  ;;

  let label = function
    | Owner -> "Owner · Read/write"
    | Writer -> "Read/write"
    | Reader -> "Read-only"
  ;;
end

type labels =
  { named_pin : (P.Id.Prompt_revision.t * string) option
  ; named_workspace : (P.Id.Workspace_instance.t * string) option
  }

module Host = struct
  type t =
    { id : P.Id.Server.t
    ; name : string
    }

  let of_reference reference friendly =
    let id = P.Session_ref.server_id reference in
    let name =
      match friendly with
      | Some (server, label) when P.Id.Server.equal id server -> label
      | Some _ | None -> P.Id.Server.to_string id
    in
    { id; name }
  ;;

  let id t = t.id
  let name t = t.name
end

type facts =
  { access : Access.t
  ; agent : string
  ; workspace : string
  ; host : Host.t
  ; session : P.Id.Session.t
  ; workspace_id : P.Id.Workspace_instance.t option
  ; pin : P.Id.Prompt_revision.t option
  ; desired : P.Session.desired_state
  }

type t =
  | Current of facts
  | Reconnecting of Host.t
  | Disconnected of Host.t
  | Unavailable

let exact_session reference (fields : P.Public.Snapshot.Fields.t) =
  P.Id.Session.equal fields.session.id (P.Session_ref.session_id reference)
  && Option.for_all fields.lifecycle ~f:(fun lifecycle ->
    P.Session_ref.equal
      reference
      (P.Session_lifecycle.Expected.reference
         (P.Session_lifecycle.Observation.expected lifecycle)))
;;

let current reference = function
  | Some state when Option.exists (State.session state) ~f:(P.Session_ref.equal reference)
    ->
    (match State.view state with
     | Ready { projection; mode } ->
       let fields = P.Public.Snapshot.fields (Projection.snapshot projection) in
       (match Projection.synchronization projection with
        | Current when exact_session reference fields -> Some (fields.session, mode)
        | Current | Snapshot_required _ -> None)
     | Opening
     | Unattached _
     | Created_unattached _
     | Recovering _
     | Failed _
     | Access_fenced _
     | Detached -> None)
  | Some _ | None -> None
;;

let labels ~reference ~agent ~workspace state =
  let session = Option.map (current reference state) ~f:fst in
  { named_pin =
      Option.bind session ~f:(fun session ->
        Option.map session.prompt_revision ~f:(fun pin -> pin, agent))
  ; named_workspace =
      Option.bind session ~f:(fun session ->
        Option.map session.workspace_instance ~f:(fun workspace_id ->
          workspace_id, workspace))
  }
;;

let name id captured ~equal ~default =
  match id, captured with
  | Some actual, Some (original, label) when equal actual original -> label
  | _ -> default
;;

let observe ~reference ~labels ?pin_label ?host_name state =
  let host () = Host.of_reference reference host_name in
  match current reference state with
  | Some (session, mode) ->
    let refreshed_pin =
      Option.filter pin_label ~f:(fun (pin, _) ->
        Option.exists session.prompt_revision ~f:(P.Id.Prompt_revision.equal pin))
    in
    let agent =
      name
        session.prompt_revision
        (Option.first_some refreshed_pin labels.named_pin)
        ~equal:P.Id.Prompt_revision.equal
        ~default:
          (if Option.is_some session.prompt_revision
           then "Pinned agent definition"
           else "Agent definition unavailable")
    in
    let workspace =
      name
        session.workspace_instance
        labels.named_workspace
        ~equal:P.Id.Workspace_instance.equal
        ~default:
          (if Option.is_some session.workspace_instance
           then "Workspace instance"
           else "Workspace unavailable")
    in
    Current
      { access = Access.of_mode mode
      ; agent
      ; workspace
      ; host = host ()
      ; session = session.id
      ; workspace_id = session.workspace_instance
      ; pin = session.prompt_revision
      ; desired = session.desired_state
      }
  | None ->
    (match Option.map state ~f:State.view with
     | Some (Recovering (Some projection, status))
       when Option.exists state ~f:(fun state ->
              Option.exists (State.session state) ~f:(P.Session_ref.equal reference))
            && exact_session
                 reference
                 (P.Public.Snapshot.fields (Projection.snapshot projection)) ->
       (match status with
        | Reconnecting _ -> Reconnecting (host ())
        | Disconnected -> Disconnected (host ())
        | Connected | Failed _ -> Unavailable)
     | Some _ | None -> Unavailable)
;;

let fingerprint revision =
  P.Id.Prompt_revision.to_string revision
  |> Digestif.SHA256.digest_string
  |> Digestif.SHA256.to_hex
  |> Fn.flip String.prefix 10
;;
