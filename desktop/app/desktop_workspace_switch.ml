open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Authority = Library_service.Scope
module Pages = Library_pages
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Theme = Desktop_theme

type source =
  { scope : Authority.t
  ; host : string
  ; selected : P.Id.Workspace_definition.t option
  ; known_name : string option
  ; legacy : Library_browser.legacy_labels option
  ; select : P.Id.Workspace_definition.t -> string -> Workbench.action
  }

type counts =
  { by_workspace : P.Id.Workspace_definition.t list
  ; complete : bool
  }

type picker =
  { source : source option
  ; pages : P.Workspace.t Library_service.Offered.t Pages.t
  ; mutable counts : counts option
  ; mutable current : P.Workspace.t Library_service.Offered.t option
  ; mutable work : Scope.Task.t option
  ; mutable error : string option
  }

type t =
  { mutable picker : picker option
  ; mutable last_name : (source * string) option
  }

let create () = { picker = None; last_name = None }

let close t =
  Option.iter t.picker ~f:(fun picker ->
    t.picker <- None;
    Option.iter picker.work ~f:Scope.Task.cancel)
;;

let retire t =
  close t;
  t.last_name <- None
;;

let is_open t picker = Option.exists t.picker ~f:(phys_equal picker)

let dismiss t picker ~changed =
  Effect.of_thunk (fun () ->
    if is_open t picker
    then (
      close t;
      changed ()))
;;

let failure =
  P.Error.create
    Interrupted
    ~retryable:true
    ~message:"The workspace catalog could not be read."
    ()
;;

let start picker ~app_scope ~f ~on_result ~on_unavailable =
  match Scope.start app_scope ~f ~on_result with
  | Ok task -> picker.work <- Some task
  | Error _ -> on_unavailable ()
;;

let session_counts scope =
  if not (Authority.has_scope scope P.Scope.View_session_transcript)
  then None
  else (
    let query =
      Library_service.catalog_query
        ~organization:P.Session_organization.Query.default
        ~workspace_id:None
        ~archive:Active
    in
    let query = { query with page = { limit = 50; cursor = None } } in
    Result.ok (Library_service.sessions scope query)
    |> Option.map ~f:(fun (page : P.Session_catalog.t P.Page.t) ->
      { by_workspace =
          List.filter_map page.items ~f:(fun row ->
            Library_service.original_workspace_id row.session)
      ; complete = Option.is_none page.next_cursor
      }))
;;

let read_unlisted_current source (page : _ P.Page.t) =
  Option.bind source.selected ~f:(fun id ->
    let listed =
      List.exists page.items ~f:(fun offered ->
        Option.exists
          (Library_service.Offered.row offered)
          ~f:(fun (row : P.Workspace.t) -> P.Id.Workspace_definition.equal row.id id))
    in
    if listed then None else Result.ok (Library_service.workspace source.scope id))
;;

let remember_current t source (page : _ P.Page.t) current =
  let exact_name =
    Option.bind source.selected ~f:(fun id ->
      List.find_map
        (Option.to_list current @ page.items)
        ~f:(fun offered ->
          Option.bind
            (Library_service.Offered.row offered)
            ~f:(fun (row : P.Workspace.t) ->
              Option.some_if
                (P.Id.Workspace_definition.equal row.id id)
                (Library_browser.workspace_label ~legacy:source.legacy row))))
  in
  t.last_name
  <- Option.map (Option.first_some exact_name source.known_name) ~f:(fun name ->
       source, name)
;;

let load t picker source ~app_scope ~changed direction =
  if is_open t picker && Authority.is_current source.scope && Option.is_none picker.work
  then
    Option.iter (Pages.open_page picker.pages direction) ~f:(fun request ->
      let page = { P.Page.Request.limit = 8; cursor = Pages.cursor request } in
      let initial = Option.is_none page.cursor in
      picker.error <- None;
      let read () =
        let open Result.Let_syntax in
        let%bind rows = Library_service.workspaces source.scope page in
        let observed =
          if initial
          then Some (session_counts source.scope, read_unlisted_current source rows)
          else None
        in
        let%map () = Authority.check source.scope in
        rows, observed
      in
      let finish result =
        picker.work <- None;
        let rows =
          Result.map result ~f:(fun (rows, observed) ->
            Option.iter observed ~f:(fun (counts, current) ->
              picker.counts <- counts;
              picker.current <- current;
              remember_current t source rows current);
            rows)
        in
        ignore (Pages.finish picker.pages request rows : bool)
      in
      let on_result result =
        if is_open t picker && Authority.is_current source.scope
        then (
          finish (Result.ok result |> Option.value ~default:(Error failure));
          changed ());
        Effect.Ignore
      in
      start picker ~app_scope ~f:read ~on_result ~on_unavailable:(fun () ->
        finish (Error failure));
      changed ())
;;

let open_picker t ~app_scope ~source ~changed =
  Effect.of_thunk (fun () ->
    if Option.is_none t.picker
    then (
      let source =
        Option.filter source ~f:(fun source -> Authority.is_current source.scope)
      in
      let picker =
        { source
        ; pages = Pages.create ()
        ; counts = None
        ; current = None
        ; work = None
        ; error = None
        }
      in
      t.picker <- Some picker;
      Option.iter source ~f:(fun source -> load t picker source ~app_scope ~changed First);
      changed ()))
;;

let choose t picker source ~app_scope ~changed id dismiss_drawer =
  Effect.of_thunk (fun () ->
    if is_open t picker && Authority.is_current source.scope && Option.is_none picker.work
    then (
      picker.error <- None;
      let verify () =
        let open Result.Let_syntax in
        let%bind offered = Library_service.workspace source.scope id in
        let%bind row =
          match Library_service.Offered.row offered with
          | Some row when P.Id.Workspace_definition.equal row.id id -> Ok row
          | _ -> Error (P.Error.invalid_request "This workspace is no longer current.")
        in
        let%map () = Authority.check source.scope in
        Library_browser.workspace_label ~legacy:source.legacy row
      in
      let on_result result =
        if is_open t picker && Authority.is_current source.scope
        then (
          picker.work <- None;
          match Result.ok result |> Option.value ~default:(Error failure) with
          | Ok label ->
            close t;
            changed ();
            Effect.Many [ dismiss_drawer (); source.select id label ]
          | Error error ->
            picker.error <- Some error.message;
            changed ();
            Effect.Ignore)
        else Effect.Ignore
      in
      start picker ~app_scope ~f:verify ~on_result ~on_unavailable:(fun () ->
        picker.error <- Some failure.message);
      changed ()))
;;

let count_label picker id =
  match picker.counts with
  | None -> "Session count unavailable"
  | Some counts ->
    let n = List.count counts.by_workspace ~f:(P.Id.Workspace_definition.equal id) in
    let count =
      Printf.sprintf "%d %s" n (if Int.equal n 1 then "session" else "sessions")
    in
    if counts.complete
    then count
    else if n > 0
    then "At least " ^ count
    else "Session count unavailable"
;;

let surface_name name =
  if
    String.is_empty name
    || (not (Stdlib.String.is_valid_utf_8 name))
    || String.contains name '\000'
  then "Unnamed workspace"
  else if String.length name <= 3900
  then name
  else (
    let rec boundary index =
      if Char.to_int name.[index] land 0xc0 = 0x80 then boundary (index - 1) else index
    in
    String.prefix name (boundary 3897) ^ "…")
;;

let key = Gpuio.Key.of_string_exn
let px = Gpuio.Length.px_exn
let style = Gpuio.Style.create_exn

let render t ~app_scope ~resources ~layout ~source ~changed ~dismiss_drawer =
  let compact = Workbench.Layout.compact layout in
  let button = Theme.button ~compact in
  let selected_name =
    Option.bind source ~f:(fun source ->
      match source.known_name with
      | Some _ as name -> name
      | None ->
        Option.bind t.last_name ~f:(fun (original, name) ->
          Option.some_if
            (Authority.is_current original.scope
             && Authority.same_approval source.scope original.scope
             && Option.equal
                  P.Id.Workspace_definition.equal
                  source.selected
                  original.selected)
            name))
  in
  let selected_name = Option.map selected_name ~f:surface_name in
  let trigger =
    let label =
      Option.value_map selected_name ~default:"Choose workspace" ~f:(fun name ->
        "Workspace: " ^ name)
    in
    Workbench.workspace_plate
      resources
      ~compact
      ~name:(Option.value selected_name ~default:"Select workspace")
      ~label
      ~on_press:(Some (fun () -> open_picker t ~app_scope ~source ~changed))
  in
  let dialog =
    Option.map t.picker ~f:(fun picker ->
      let cancel =
        button
          ~key:(key "cancel-workspace-selector")
          ~kind:Quiet
          ~label:"Cancel"
          ~on_press:(fun () -> dismiss t picker ~changed)
          ()
      in
      let rows =
        match picker.source with
        | None -> [ Theme.text ~tone:Secondary "No verified runtime is available." ]
        | Some source when not (Authority.is_current source.scope) ->
          [ Theme.text ~tone:Secondary "This runtime changed. Reopen Workspaces." ]
        | Some source ->
          let row offered =
            Option.bind
              (Library_service.Offered.row offered)
              ~f:(fun (workspace : P.Workspace.t) ->
                let name =
                  Library_browser.workspace_label ~legacy:source.legacy workspace
                  |> surface_name
                in
                let count = count_label picker workspace.id in
                let current =
                  Option.exists
                    source.selected
                    ~f:(P.Id.Workspace_definition.equal workspace.id)
                in
                let accessible_name =
                  name ^ ", " ^ count ^ if current then ", current workspace" else ""
                in
                Result.ok
                  (View.button_with_content
                     ~key:
                       (key
                          ("workspace-" ^ P.Id.Workspace_definition.to_string workspace.id))
                     ~style:
                       (Style.merge
                          [ Theme.button_style ~kind:Default ~compact
                          ; style [ Min_height (px 54.); Padding (px 8.) ]
                          ])
                     ~accessible_name
                     ~disabled:(Option.is_some picker.work)
                     ~on_click:(fun () ->
                       choose
                         t
                         picker
                         source
                         ~app_scope
                         ~changed
                         workspace.id
                         dismiss_drawer)
                     (View.row
                        ~style:(style [ Align_items Center; Gap (px 9.); Grow 1. ])
                        [ Resources.icon
                            resources
                            Workspace
                            ~size:16.
                            ~color:(Theme.color Accent)
                            ()
                        ; View.column
                            ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 2.) ])
                            [ Theme.text ~size:13. ~weight:650 name
                            ; Theme.text ~size:11. ~tone:Secondary count
                            ]
                        ; Theme.text ~tone:Accent (if current then "✓" else "›")
                        ])))
          in
          let page =
            match Pages.state picker.pages with
            | Unloaded | Loading _ -> [ Theme.text ~tone:Secondary "Loading workspaces…" ]
            | Ready page ->
              let current =
                if Int.equal (Pages.number picker.pages) 1
                then Option.to_list picker.current
                else []
              in
              (match List.filter_map (current @ page.items) ~f:row with
               | [] ->
                 [ Theme.text
                     ~tone:Secondary
                     "No workspaces are available for this account."
                 ]
               | rows -> rows)
            | Failed { error; _ } -> [ Theme.text ~tone:Secondary error.message ]
          in
          let nav direction label =
            button
              ~kind:Quiet
              ~label
              ~on_press:(fun () ->
                Effect.of_thunk (fun () ->
                  load t picker source ~app_scope ~changed direction))
              ()
          in
          let links =
            let first =
              match Pages.state picker.pages with
              | Failed _ -> [ nav First "Refresh workspaces" ]
              | Unloaded | Loading _ | Ready _ ->
                if Pages.can_restart picker.pages
                then [ nav First "First workspaces" ]
                else []
            in
            first
            @ (if Pages.can_previous picker.pages
               then [ nav Previous "Previous workspaces" ]
               else [])
            @ if Pages.can_next picker.pages then [ nav Next "More workspaces" ] else []
          in
          (Theme.text ~size:11. ~tone:Secondary source.host :: page)
          @ Option.to_list (Option.map picker.error ~f:(Theme.text ~tone:Attention))
          @ links
      in
      let max_height = Float.max 100. (Workbench.Layout.height layout *. 0.58) in
      let content =
        View.column
          ~style:(style [ Gap (px 7.); Min_height (px 0.) ])
          [ Library_style.heading (if compact then 19. else 22.) "Workspaces"
          ; View.column
              ~style:
                (style [ Gap (px 4.); Max_height (px max_height); Overflow_y Scroll ])
              rows
          ; cancel
          ]
      in
      let config =
        Overlay.Config.create
          ~label:"Workspaces"
          ~width:
            (Float.clamp_exn (Workbench.Layout.width layout -. 28.) ~min:1. ~max:480.)
          ()
        |> Or_error.ok_exn
      in
      View.dialog
        ~key:(key "workspaces-dialog")
        ~style:
          (style
             [ Padding (px (if compact then 13. else 17.))
             ; Border_width 1.
             ; Border_color (Gpuio.Color.rgb_exn 0x515064)
             ; Radius 18.
             ; Background (Theme.gradient ~angle:145. 0x292a3a 0x20212e)
             ])
        ~backdrop:(Color.rgba ~red:11 ~green:12 ~blue:22 ~alpha:150 |> Or_error.ok_exn)
        ~config
        ~on_dismiss:(fun _ -> dismiss t picker ~changed)
        (Some content))
  in
  { Workbench.trigger; dialog }
;;
