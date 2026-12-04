open! Core
open Ochat_desktop_ui
module Authority = Library_service.Scope
module Endpoint = Desktop_studio.Endpoint
module Borrowed = Borrowed_conversations

type catalog =
  | Single of
      { authority : Library_service.Scope.t
      ; query : Agent_protocol.Session.List_request.t
      ; selection : Library_hosts.selection
      }
  | All_hosts of Library_aggregate.Search.scope

type t =
  { catalog : catalog
  ; embedded_workspace : string option
  ; more :
      Agent_protocol.Search_term.t
      -> still_selected:(unit -> bool)
      -> Workbench.context
      -> Workbench.action
  }

let current = function
  | Single { authority; _ } -> Authority.is_current authority
  | All_hosts scope -> Library_aggregate.Search.is_current scope
;;

let studio
      studio
      ~(origin : Workbench.Route.selection option)
      ~local
      ~named
      ~host
      ~borrowed
      ~approval_readable
      ~session
  =
  let open Option.Let_syntax in
  let view = Desktop_studio.view studio in
  let studio_visit = Desktop_studio.visit_generation studio in
  let endpoint_current () =
    let fresh = Desktop_studio.view studio in
    Int.equal studio_visit (Desktop_studio.visit_generation studio)
    && Option.equal Endpoint.equal view.endpoint fresh.endpoint
    && Option.equal (fun (_, x) (_, y) -> Int.equal x y) view.local fresh.local
  in
  let%bind selection, authority =
    match view.endpoint, view.local with
    | Some endpoint, _ when Endpoint.is_borrowed endpoint ->
      let%bind selected = origin in
      let%bind approval = selected.approval in
      let%bind target =
        Borrowed.find
          borrowed
          ~approval
          ~reference:selected.reference
          ~generation:selected.generation
      in
      let host = target.host in
      let selected () =
        approval_readable ()
        && Borrowed.is_current borrowed target
        && Endpoint.admits endpoint (Borrowed_host.runtime host)
        && endpoint_current ()
      in
      Option.some_if (selected ()) (named (Borrowed_host.profile host) ~selected)
    | Some endpoint, _ ->
      let%bind host = host () in
      if Endpoint.admits endpoint (Local_host.runtime host) then local () else None
    | None, Some _ -> local ()
    | None, None -> None
  in
  let%map workspace =
    match origin, selection with
    | Some { approval = None; _ }, Library_hosts.This_mac
    | Some { approval = Some _; _ }, Named _ ->
      (* An originating session's workspace is meaningful only on that runtime.
             An unavailable session must never widen a scoped search. *)
      Option.bind origin ~f:session |> Option.map ~f:Library_service.original_workspace_id
    | _ -> Some None
  in
  selection, Authority.restrict authority ~current:endpoint_current, workspace
;;
