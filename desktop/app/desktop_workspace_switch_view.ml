open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme

type action = unit -> Workbench.action

type row =
  { id : Agent_protocol.Id.Workspace_definition.t
  ; name : string
  ; count : string
  ; current : bool
  ; busy : bool
  ; select : action
  }

type page =
  | Loading
  | Ready of row list
  | Failed of string

type page_action =
  | Refresh
  | First
  | Previous
  | More

type catalog =
  | Unavailable
  | Retired
  | Current of
      { host : string
      ; page : page
      ; error : string option
      ; navigation : (page_action * action) list
      }

type dialog =
  { catalog : catalog
  ; dismiss : action
  }

let key = Gpuio.Key.of_string_exn
let px = Gpuio.Length.px_exn
let style = Gpuio.Style.create_exn

let render_row row ~resources ~compact =
  let accessible_name =
    row.name ^ ", " ^ row.count ^ if row.current then ", current workspace" else ""
  in
  Result.ok
    (View.button_with_content
       ~key:(key ("workspace-" ^ Agent_protocol.Id.Workspace_definition.to_string row.id))
       ~style:
         (Style.merge
            [ Theme.button_style ~kind:Default ~compact
            ; style [ Min_height (px 54.); Padding (px 8.) ]
            ])
       ~accessible_name
       ~disabled:row.busy
       ~on_click:row.select
       (View.row
          ~style:(style [ Align_items Center; Gap (px 9.); Grow 1. ])
          [ Resources.icon resources Workspace ~size:16. ~color:(Theme.color Accent) ()
          ; View.column
              ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 2.) ])
              [ Theme.text ~size:13. ~weight:650 row.name
              ; Theme.text ~size:11. ~tone:Secondary row.count
              ]
          ; Theme.text ~tone:Accent (if row.current then "✓" else "›")
          ]))
;;

let render_page page ~resources ~compact =
  match page with
  | Loading -> [ Theme.text ~tone:Secondary "Loading workspaces…" ]
  | Failed message -> [ Theme.text ~tone:Secondary message ]
  | Ready rows ->
    (match List.filter_map rows ~f:(fun row -> render_row row ~resources ~compact) with
     | [] ->
       [ Theme.text ~tone:Secondary "No workspaces are available for this account." ]
     | rows -> rows)
;;

let render_catalog catalog ~resources ~compact =
  match catalog with
  | Unavailable ->
    [ Theme.text
        ~tone:Secondary
        "Select a connected runtime in Sessions that can list workspaces."
    ]
  | Retired -> [ Theme.text ~tone:Secondary "This runtime changed. Reopen Workspaces." ]
  | Current { host; page; error; navigation } ->
    let navigation =
      List.map navigation ~f:(fun (action, on_press) ->
        let label =
          match action with
          | Refresh -> "Refresh workspaces"
          | First -> "First workspaces"
          | Previous -> "Previous workspaces"
          | More -> "More workspaces"
        in
        Theme.button ~compact ~kind:Quiet ~label ~on_press ())
    in
    (Theme.text ~size:11. ~tone:Secondary host :: render_page page ~resources ~compact)
    @ Option.to_list (Option.map error ~f:(Theme.text ~tone:Attention))
    @ navigation
;;

let render_dialog { catalog; dismiss } ~resources ~layout ~compact =
  let cancel =
    Theme.button
      ~compact
      ~key:(key "cancel-workspace-selector")
      ~kind:Quiet
      ~label:"Cancel"
      ~on_press:dismiss
      ()
  in
  let max_height = Float.max 100. (Workbench.Layout.height layout *. 0.58) in
  let content =
    View.column
      ~style:(style [ Gap (px 7.); Min_height (px 0.) ])
      [ Library_style.heading (if compact then 19. else 22.) "Workspaces"
      ; View.column
          ~style:(style [ Gap (px 4.); Max_height (px max_height); Overflow_y Scroll ])
          (render_catalog catalog ~resources ~compact)
      ; cancel
      ]
  in
  let config =
    Overlay.Config.create
      ~label:"Workspaces"
      ~width:(Float.clamp_exn (Workbench.Layout.width layout -. 28.) ~min:1. ~max:480.)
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
    ~on_dismiss:(fun _ -> dismiss ())
    (Some content)
;;

let render ~resources ~layout ~selected_name ~open_picker ~dialog =
  let compact = Workbench.Layout.compact layout in
  let label =
    Option.value_map selected_name ~default:"Choose workspace" ~f:(fun name ->
      "Workspace: " ^ name)
  in
  let trigger =
    Workbench.workspace_plate
      resources
      ~compact
      ~name:(Option.value selected_name ~default:"Select workspace")
      ~label
      ~on_press:(Some open_picker)
  in
  let dialog =
    Option.map dialog ~f:(fun dialog -> render_dialog dialog ~resources ~layout ~compact)
  in
  { Workbench.trigger; dialog }
;;
