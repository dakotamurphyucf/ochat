open! Core
open Ochat_desktop_ui
module Choice = Gpuio.Choice
module Scope = Library_service.Scope
module Effect = Bonsai.Effect

type catalog =
  { scope : Scope.t
  ; profile : Library_hosts.Profile.t option
  ; current : unit -> bool
  ; initial_workspace : Library_chooser.initial_workspace
  }

type host_option =
  { choice : Choice.t
  ; catalog : catalog
  }

type t =
  { current : unit -> bool
  ; navigate : Workbench.Route.t -> Workbench.action
  ; options : host_option list
  ; mutable selection : host_option option
  }

let create ~revision ~current ~navigate ~workspace ~embedded ~peers =
  let named =
    List.filter_map (Library_read_peers.profiles peers) ~f:(fun profile ->
      let open Option.Let_syntax in
      let%bind scope = Library_read_peers.authority peers profile in
      let required =
        [ Agent_protocol.Scope.View_session_transcript
        ; List_workspaces
        ; List_prompts
        ; Create_sessions
        ]
      in
      Option.some_if
        (List.for_all required ~f:(Scope.has_scope scope))
        (Library_hosts.Profile.name profile, scope, Some profile))
  in
  let embedded = Option.map embedded ~f:(fun scope -> "This Mac", scope, None) in
  let options =
    List.filter_mapi
      (Option.to_list embedded @ named)
      ~f:(fun index (label, scope, profile) ->
        let current () = current () && Scope.is_current scope in
        let initial_workspace =
          match workspace, profile with
          | Some id, _ -> Library_chooser.Original (Some id)
          | None, None -> Embedded_default
          | None, Some _ -> No_preference
        in
        (* These fixed IDs belong to this mounted picker. A retired option's ID
         never resolves to a different scope when the visible list contracts. *)
        let id =
          Choice.Id.of_string (Printf.sprintf "runtime-%d-%d" revision index)
          |> Or_error.ok_exn
        in
        if current ()
        then
          Option.map
            (Result.ok (Choice.create ~id ~label ()))
            ~f:(fun choice ->
              { choice; catalog = { scope; profile; current; initial_workspace } })
        else None)
  in
  Option.some_if
    (not (List.is_empty options))
    { current; navigate; options; selection = None }
;;

let is_current t = t.current ()
let navigate t = t.navigate
let current_option option_ = option_.catalog.current ()
let selection t = Option.filter t.selection ~f:current_option
let selected t = Option.map (selection t) ~f:(fun option_ -> option_.catalog)

let render t ~compact ~active ~changed ~cancel ~confirm =
  let open Gpuio in
  let options = List.filter t.options ~f:current_option in
  let selected = Option.map (selection t) ~f:(fun option_ -> Choice.id option_.choice) in
  let content =
    if List.is_empty options
    then Desktop_theme.text ~tone:Secondary "No connected runtime can create a session."
    else (
      let collection =
        List.map options ~f:(fun option_ -> option_.choice)
        |> Choice.Collection.create
        |> Or_error.ok_exn
      in
      let config =
        Choice.Config.create
          ~label:"Runtime host for new session"
          ~options:collection
          ~selected
          ()
        |> Or_error.ok_exn
      in
      View.select
        ~key:(Key.of_string_exn "new-session-runtime")
        ~style:(Desktop_theme.button_style ~kind:Default ~compact)
        ~config
        ~on_select:(fun id ->
          Effect.of_thunk (fun () ->
            if active ()
            then
              List.find options ~f:(fun option_ ->
                Choice.Id.equal id (Choice.id option_.choice) && current_option option_)
              |> Option.iter ~f:(fun option_ ->
                t.selection <- Some option_;
                changed ())))
        ())
  in
  Confirmation_sheet.create_with_content
    ~key:(Key.of_string_exn "new-session-runtime-choice")
    ~title:"Choose a runtime host"
    ~standard:true
    ~width:360.
    ~content
    ~cancel
    ~confirm_label:"Continue"
    ~confirm
    ~confirm_enabled:(Option.is_some selected)
    ~destructive:false
    ~compact
    ()
;;
