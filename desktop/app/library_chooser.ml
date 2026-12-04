open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module S = Library_service
module Pages = Library_pages
module Effect = Bonsai.Effect
module Scope = Gpuio_eio.Scope

type initial_workspace =
  | No_preference
  | Embedded_default
  | Original of P.Id.Workspace_definition.t option

type 'a choices =
  { page : 'a S.Offered.t Pages.state
  ; selected : 'a S.Offered.t option
  ; restart : bool
  ; previous : bool
  ; next : bool
  }

type t =
  { scope : S.Scope.t
  ; app_scope : Scope.t
  ; current : unit -> bool
  ; changed : unit -> unit
  ; workspaces : P.Workspace.t S.Offered.t Pages.t
  ; agents : P.Prompt.t S.Offered.t Pages.t
  ; mutable workspace : P.Workspace.t S.Offered.t option
  ; mutable agent : P.Prompt.t S.Offered.t option
  ; mutable prefer_legacy : bool
  ; recovery : bool
  ; mutable workspace_notice : string option
  }

let workspace_usable (row : P.Workspace.t) =
  P.Workspace.equal_availability row.availability Available
;;

let agent_problem t (row : P.Prompt.t) =
  match row.enabled, row.current_revision, row.availability with
  | false, _, _ -> Some "Disabled on this runtime"
  | _, _, Unavailable { reason } -> Some reason
  | true, None, Available -> Some "No prepared revision"
  | true, Some _, Available ->
    (match Option.bind t.workspace ~f:S.Offered.row with
     | None -> Some "Choose the workspace first"
     | Some workspace ->
       if
         List.mem
           row.allowed_workspaces
           workspace.id
           ~equal:P.Id.Workspace_definition.equal
       then None
       else Some "Unavailable for the selected workspace")
;;

let snapshot pages selected =
  { page = Pages.state pages
  ; selected
  ; restart = Pages.can_restart pages
  ; previous = Pages.can_previous pages
  ; next = Pages.can_next pages
  }
;;

let creation_denied t =
  t.recovery
  && S.Scope.is_verified t.scope
  && not (S.Scope.has_scope t.scope P.Scope.Create_sessions)
;;

let is_current t = t.current () && not (creation_denied t)

let check t =
  if is_current t
  then S.Scope.check t.scope
  else
    Error (P.Error.invalid_request "The selected creation catalog is no longer current.")
;;

let configured_workspace t =
  Option.bind (Option.bind t.workspace ~f:S.Offered.row) ~f:(fun workspace ->
    Option.some_if
      (not (String.equal workspace.P.Workspace.name "embedded.workspace"))
      workspace.id)
;;

let workspaces t = snapshot t.workspaces (if creation_denied t then None else t.workspace)
let agents t = snapshot t.agents (if creation_denied t then None else t.agent)

let workspace_notice t =
  if t.recovery && not (t.current ())
  then
    Some
      "The original runtime is no longer verified. Close this form and review its \
       connection."
  else if creation_denied t
  then Some "This account can no longer create sessions on the original runtime."
  else t.workspace_notice
;;

let no_ready_agent t =
  Option.is_some t.workspace
  &&
  match Pages.state t.agents with
  | Ready page when not (Pages.can_previous t.agents || Pages.can_next t.agents) ->
    not
      (List.exists page.items ~f:(fun offered ->
         Option.exists (S.Offered.row offered) ~f:(fun row ->
           Option.is_none (agent_problem t row))))
  | Ready _ | Unloaded | Loading _ | Failed _ -> false
;;

let clear t error =
  t.workspace <- None;
  t.agent <- None;
  Pages.fence t.workspaces error;
  Pages.fence t.agents error;
  t.changed ()
;;

let find_ready pages ~f =
  match Pages.state pages with
  | Pages.Ready page ->
    List.find page.items ~f:(fun row -> Option.exists (S.Offered.row row) ~f)
  | _ -> None
;;

let choose_legacy t =
  if t.prefer_legacy
  then (
    t.workspace
    <- Option.first_some
         t.workspace
         (find_ready t.workspaces ~f:(fun row ->
            String.equal row.name "embedded.workspace" && workspace_usable row));
    t.agent
    <- Option.first_some
         t.agent
         (find_ready t.agents ~f:(fun row ->
            String.equal row.name "embedded.prompt"
            && Option.is_none (agent_problem t row))))
;;

let publish t apply =
  let f () =
    if t.current ()
    then (
      match S.Scope.publish t.scope apply with
      | Ok () -> ()
      | Error error when t.current () -> clear t error
      | Error _ -> ())
  in
  if t.current ()
  then (
    match Scope.start t.app_scope ~f ~on_result:(fun _ -> Effect.Ignore) with
    | Ok _ -> ()
    | Error _ -> clear t (P.Error.invalid_request "The app is closing."))
;;

let fetch t pages read direction =
  if t.current ()
  then
    Option.iter (Pages.open_page pages direction) ~f:(fun request ->
      let f () =
        read t.scope { P.Page.Request.limit = 12; cursor = Pages.cursor request }
      in
      let on_result result =
        Effect.of_thunk (fun () ->
          publish t (fun () ->
            let result =
              Result.join
                (Result.map_error result ~f:(fun _ ->
                   P.Error.invalid_request "The catalog request could not finish."))
            in
            match result with
            | Error ({ P.Error.code = Permission_denied | Unauthenticated; _ } as error)
              -> clear t error
            | _ ->
              if Pages.finish pages request result
              then (
                choose_legacy t;
                t.changed ())))
      in
      match Scope.start t.app_scope ~f ~on_result with
      | Ok _ -> t.changed ()
      | Error _ -> clear t (P.Error.invalid_request "The app is closing."))
;;

let refresh t =
  t.workspace <- None;
  t.agent <- None;
  fetch t t.workspaces S.workspaces First;
  fetch t t.agents S.prompts First
;;

let preselect_original t workspace_id =
  let unavailable =
    "The original workspace is unavailable. Choose a workspace on this runtime."
  in
  let f () = S.workspace t.scope workspace_id in
  let on_result result =
    Effect.of_thunk (fun () ->
      publish t (fun () ->
        if Option.is_none t.workspace
        then (
          (match result with
           | Ok (Ok offered)
             when Option.exists (S.Offered.row offered) ~f:workspace_usable ->
             t.workspace <- Some offered
           | Ok (Ok _ | Error _) | Error _ -> t.workspace_notice <- Some unavailable);
          t.changed ())))
  in
  match Scope.start t.app_scope ~f ~on_result with
  | Ok _ -> ()
  | Error _ -> t.workspace_notice <- Some unavailable
;;

let create ~scope ~app_scope ~current ~changed ~initial_workspace =
  let prefer_legacy, recovery, workspace_notice =
    match initial_workspace with
    | No_preference -> false, false, None
    | Embedded_default -> true, false, None
    | Original (Some _) -> false, true, None
    | Original None ->
      ( false
      , true
      , Some
          "The original session has no configured workspace to preselect. Choose a \
           workspace on this runtime." )
  in
  let t =
    { scope
    ; app_scope
    ; current
    ; changed
    ; workspaces = Pages.create ()
    ; agents = Pages.create ()
    ; workspace = None
    ; agent = None
    ; prefer_legacy
    ; recovery
    ; workspace_notice
    }
  in
  refresh t;
  (match initial_workspace with
   | Original (Some id) -> preselect_original t id
   | No_preference | Embedded_default | Original None -> ());
  t
;;

let act t f = Effect.of_thunk (fun () -> publish t f)

let select_workspace t offered =
  act t (fun () ->
    Option.iter (S.Offered.row offered) ~f:(fun row ->
      if workspace_usable row
      then (
        t.prefer_legacy <- false;
        t.workspace_notice <- None;
        t.workspace <- Some offered;
        t.agent
        <- Option.filter t.agent ~f:(fun offered ->
             Option.exists (S.Offered.row offered) ~f:(fun row ->
               Option.is_none (agent_problem t row)));
        t.changed ())))
;;

let select_agent t offered =
  act t (fun () ->
    Option.iter (S.Offered.row offered) ~f:(fun row ->
      if Option.is_none (agent_problem t row)
      then (
        t.prefer_legacy <- false;
        t.agent <- Some offered;
        t.changed ())))
;;

let move_workspaces t direction =
  Effect.of_thunk (fun () -> fetch t t.workspaces S.workspaces direction)
;;

let move_agents t direction =
  Effect.of_thunk (fun () -> fetch t t.agents S.prompts direction)
;;

let selection t =
  match t.workspace, t.agent with
  | Some workspace, Some prompt when t.current () && not (creation_denied t) ->
    let result = S.Selection.for_create t.scope ~prompt ~workspace in
    (match result with
     | Error { P.Error.code = Workspace_not_found | Workspace_unavailable; _ }
       when t.recovery
            && t.current ()
            && Option.exists t.workspace ~f:(phys_equal workspace) ->
       t.workspace <- None;
       t.agent <- None;
       t.workspace_notice
       <- Some
            "The selected workspace is unavailable. Choose another workspace on this \
             runtime.";
       t.changed ()
     | Error ({ P.Error.code = Unauthenticated | Permission_denied; _ } as error)
       when t.recovery && t.current () -> clear t error
     | _ -> ());
    result
  | _ ->
    Error
      (P.Error.invalid_request
         "Choose an available agent and workspace from this runtime.")
;;
