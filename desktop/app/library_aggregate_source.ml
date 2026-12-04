open! Core
module P = Agent_protocol
module Service = Library_service
module Authority = Service.Scope
module Activity = Service.Catalog_activity
module Profile = Library_hosts.Profile

type workspace =
  | Authorized_catalog
  | Configured of P.Id.Workspace_definition.t
  | Embedded_workspace
[@@deriving equal]

type source =
  { selection : Library_hosts.selection
  ; authority : Authority.t option
  ; legacy_labels : Library_browser.legacy_labels option
  ; still_current : unit -> bool
  }

let source ?(still_current = fun () -> true) ?legacy_labels selection authority =
  { selection; authority; legacy_labels; still_current }
;;

let selection t = t.selection

let label t =
  match t.selection with
  | This_mac -> "This Mac"
  | Named profile -> Profile.name profile
;;

let is_local t =
  match t.selection with
  | This_mac -> true
  | Named _ -> false
;;

let same_selection (a : Library_hosts.selection) (b : Library_hosts.selection) =
  match a, b with
  | Library_hosts.This_mac, This_mac -> true
  | Named a, Named b ->
    Result.equal Bool.equal (fun _ _ -> false) (Profile.same_approval a b) (Ok true)
  | _ -> false
;;

let same_source t other =
  same_selection t.selection other.selection
  && Option.equal phys_equal t.authority other.authority
;;

type 'token point =
  | Start
  | Token of 'token
  | Exhausted
  | Lost

type 'token saved_lane =
  { selection : Library_hosts.selection
  ; identity : Authority.identity option
  ; point : 'token point
  ; lookahead : 'token option Library_lookahead.position option
  }

let detach (source : source) point ~loaded ~remaining =
  { selection = source.selection
  ; identity = Option.map source.authority ~f:Authority.identity
  ; point
  ; lookahead =
      (if remaining = 0
       then None
       else Option.map loaded ~f:(fun page -> Library_lookahead.position page ~remaining))
  }
;;

let unavailable () =
  P.Error.create
    Interrupted
    ~message:"This runtime’s catalog is disconnected. Reconnect in Runtime hosts."
    ~retryable:true
    ()
;;

let denied ?(message = "This account cannot read the requested catalog.") () =
  P.Error.create Permission_denied ~message ~retryable:false ()
;;

let active t = t.still_current () && Option.exists t.authority ~f:Authority.is_current

let rebound (saved : _ saved_lane) sources =
  let current =
    List.find sources ~f:(fun (source : source) ->
      same_selection saved.selection source.selection && active source)
  in
  match current, saved.identity with
  | Some source, Some identity ->
    if Option.exists source.authority ~f:(fun a -> Authority.matches_identity a identity)
    then Ok source
    else Error (denied ~message:"The original catalog account is no longer available." ())
  | _ -> Error (unavailable ())
;;

let catalog t ~workspace ~archive =
  let open Result.Let_syntax in
  let%bind authority =
    match t.authority with
    | Some authority when active t ->
      Ok (Authority.restrict authority ~current:t.still_current)
    | Some _ | None -> Error (unavailable ())
  in
  let%map workspace_id =
    match workspace with
    | Authorized_catalog -> Ok None
    | Embedded_workspace when is_local t -> Ok None
    | Embedded_workspace ->
      Error
        (P.Error.create
           Workspace_not_found
           ~message:"The local workspace is only available on This Mac."
           ~retryable:false
           ())
    | Configured id ->
      let%bind workspace = Service.workspace authority id in
      (match Service.Offered.row workspace with
       | Some workspace when P.Id.Workspace_definition.equal id workspace.id ->
         Ok (Some id)
       | _ -> Error (denied ()))
  in
  ( authority
  , Service.catalog_query
      ~organization:P.Session_organization.Query.default
      ~workspace_id
      ~archive )
;;

let require_filter_grant (filter : Library_browser.filter) authority =
  match filter with
  | All | Running | Archived -> Ok ()
  | Needs_input -> Activity.require_security authority
;;

let source_query ?(current = fun () -> true) source ~workspace ~filter =
  let open Result.Let_syntax in
  let archive : P.Session_catalog_query.Archive_filter.t =
    match (filter : Library_browser.filter) with
    | Archived -> Archived
    | All | Running | Needs_input -> Active
  in
  let%bind authority, query = catalog source ~workspace ~archive in
  let authority = Authority.restrict authority ~current in
  let%map () = require_filter_grant filter authority in
  authority, query
;;

let missing_position = function
  | Error error -> error
  | Ok (authority, _)
    when Authority.is_verified authority
         && not (Service.Selection.can_read_transcript authority) -> denied ()
  | Ok _ ->
    P.Error.create
      Conflict
      ~message:"No saved page position for this runtime. Refresh to include it."
      ~retryable:true
      ()
;;

let cursor_conflict (error : P.Error.t) =
  P.Error.equal_code error.code Conflict
  &&
  match error.data with
  | `Object fields ->
    (match List.Assoc.find fields ~equal:String.equal "refresh_required" with
     | Some `True -> true
     | _ -> false)
  | _ -> false
;;
