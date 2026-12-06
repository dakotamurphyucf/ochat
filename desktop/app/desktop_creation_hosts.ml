open! Core
module Choice = Gpuio.Choice
module Scope = Library_service.Scope
module Profile = Library_hosts.Profile
module P = Agent_protocol

type catalog =
  { scope : Scope.t
  ; profile : Profile.t option
  ; current : unit -> bool
  ; initial_workspace : Library_chooser.initial_workspace
  }

type host =
  { id : Choice.Id.t
  ; label : string
  ; catalog : catalog
  }

type t =
  { options : host list
  ; mutable selected : host option
  }

let required =
  [ P.Scope.View_session_transcript; List_workspaces; List_prompts; Create_sessions ]
;;

let eligible scope = List.for_all required ~f:(Scope.has_scope scope)

let eligible_principal principal =
  List.for_all required ~f:(P.Principal.has_scope principal)
;;

let create ~revision ~current ~workspace ~embedded ~peers ~initial =
  let catalog scope profile =
    let current () =
      current () && Scope.is_current scope && (Option.is_none profile || eligible scope)
    in
    let initial_workspace =
      match workspace, profile with
      | Some id, _ -> Library_chooser.Original (Some id)
      | None, None -> Embedded_default
      | None, Some _ -> No_preference
    in
    { scope; profile; current; initial_workspace }
  in
  let is_initial candidate =
    Option.exists initial ~f:(fun original ->
      Scope.same_approval original.scope candidate.scope)
  in
  let named =
    List.filter_map (Library_read_peers.profiles peers) ~f:(fun profile ->
      let open Option.Let_syntax in
      let%bind scope = Library_read_peers.authority peers profile in
      Option.some_if (eligible scope) (catalog scope (Some profile)))
  in
  let embedded = Option.map embedded ~f:(fun scope -> catalog scope None) in
  let catalogs = Option.to_list embedded @ named in
  let catalogs =
    match initial with
    | None -> catalogs
    | Some original -> original :: List.filter catalogs ~f:(Fn.non is_initial)
  in
  let options =
    List.filter_mapi catalogs ~f:(fun index catalog ->
      if catalog.current () && (Option.is_none catalog.profile || eligible catalog.scope)
      then
        Some
          { id =
              Choice.Id.of_string (Printf.sprintf "runtime-%d-%d" revision index)
              |> Or_error.ok_exn
          ; label = Option.value_map catalog.profile ~default:"This Mac" ~f:Profile.name
          ; catalog
          }
      else None)
  in
  let selected =
    match initial with
    | Some _ -> List.find options ~f:(fun host -> is_initial host.catalog)
    | None -> List.find options ~f:(fun host -> Option.is_none host.catalog.profile)
  in
  { options; selected }
;;

let selected t = Option.map t.selected ~f:(fun host -> host.catalog)

let select t id =
  Option.bind
    (List.find t.options ~f:(fun host -> Choice.Id.equal id host.id))
    ~f:(fun host ->
      if host.catalog.current () && not (Option.exists t.selected ~f:(phys_equal host))
      then (
        t.selected <- Some host;
        Some host.catalog)
      else None)
;;

let config t ~busy =
  let options =
    List.map t.options ~f:(fun host ->
      Choice.create
        ~id:host.id
        ~label:host.label
        ~disabled:(not (host.catalog.current ()))
        ()
      |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  Choice.Config.create
    ~label:"Runtime host for new session"
    ~options
    ~selected:(Option.map t.selected ~f:(fun host -> host.id))
    ~disabled:
      (busy || List.for_all t.options ~f:(fun host -> not (host.catalog.current ())))
    ()
  |> Or_error.ok_exn
;;

let notice t =
  match selected t with
  | Some catalog when catalog.current () -> None
  | Some _ ->
    Some "This runtime is no longer available for creation. Choose a connected runtime."
  | None when List.exists t.options ~f:(fun host -> host.catalog.current ()) ->
    Some "Choose a runtime host to see its available workspaces."
  | None ->
    Some "No connected runtime can create a session. Review a runtime in Runtime hosts."
;;
