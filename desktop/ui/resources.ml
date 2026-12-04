open! Core
open Gpuio

module Icon = struct
  type t =
    | Brand
    | Bot
    | Close
    | User_round
    | Sessions
    | Sidebar
    | Search
    | Workspace
    | Messages
    | Runtime
    | Cpu
    | Circle_alert
    | Flask_conical
    | Activity
    | Terminal
    | Circle_check
    | Circle_x
    | Circle_minus
    | Laptop
    | Server
    | App_window
    | Link
    | Key_round
    | History
    | File_text
    | Download
    | Trash
    | Cloud_upload
    | Power
    | Arrow_right
    | Shield_alert
    | Shield_check
    | List_end
    | List_plus
    | Copy
    | Pencil
    | Unplug
    | Refresh_cw
    | Inspector_panel_right
    | Inspector_sliders_horizontal
    | Inspector_target
    | Inspector_calendar_clock
    | Inspector_layers
    | Inspector_history
  [@@deriving enumerate, equal]

  let file = function
    | Brand -> "brand.svg"
    | Bot -> "bot.svg"
    | Close -> "x.svg"
    | User_round -> "user-round.svg"
    | Sessions -> "sessions.svg"
    | Sidebar -> "sidebar.svg"
    | Search -> "search.svg"
    | Workspace -> "workspace.svg"
    | Messages -> "messages.svg"
    | Runtime -> "runtime.svg"
    | Cpu -> "cpu.svg"
    | Circle_alert -> "circle-alert.svg"
    | Flask_conical -> "flask-conical.svg"
    | Activity -> "activity.svg"
    | Terminal -> "terminal.svg"
    | Circle_check -> "circle-check.svg"
    | Circle_x -> "circle-x.svg"
    | Circle_minus -> "circle-minus.svg"
    | Laptop -> "laptop.svg"
    | Server -> "server.svg"
    | App_window -> "app-window.svg"
    | Link -> "link.svg"
    | Key_round -> "key-round.svg"
    | File_text -> "file-text.svg"
    | Download -> "download.svg"
    | Trash -> "trash-2.svg"
    | Cloud_upload -> "cloud-upload.svg"
    | History -> "history.svg"
    | Power -> "power.svg"
    | Arrow_right -> "arrow-right.svg"
    | Shield_alert -> "shield-alert.svg"
    | Shield_check -> "shield-check.svg"
    | List_end -> "list-end.svg"
    | List_plus -> "list-plus.svg"
    | Copy -> "copy.svg"
    | Pencil -> "pencil.svg"
    | Unplug -> "unplug.svg"
    | Refresh_cw -> "refresh-cw.svg"
    | Inspector_panel_right -> "inspector-panel-right.svg"
    | Inspector_sliders_horizontal -> "inspector-sliders-horizontal.svg"
    | Inspector_target -> "inspector-target.svg"
    | Inspector_calendar_clock -> "inspector-calendar-clock.svg"
    | Inspector_layers -> "inspector-layers.svg"
    | Inspector_history -> "inspector-history.svg"
  ;;
end

type resource =
  | Icon of Icon.t
  | Repl_glow
  | Collection_layers
  | Manage_header_dots
[@@deriving equal]

type t = (resource * Asset.Source.t) list
type registered = (resource * Asset.Handle.t) list

let resource_file = function
  | Icon icon -> Icon.file icon
  | Repl_glow -> "repl-glow.svg"
  | Collection_layers -> "collection-layers.svg"
  | Manage_header_dots -> "manage-header-dots.svg"
;;

let load root =
  let resources =
    [ Repl_glow; Collection_layers; Manage_header_dots ]
    @ List.map Icon.all ~f:(fun icon -> Icon icon)
  in
  List.filter_map resources ~f:(fun resource ->
    let name = resource_file resource in
    let file = Eio.Path.(root / name) in
    let bytes =
      try
        Eio.Path.with_open_in
          file
          (Eio.Buf_read.parse ~max_size:4096 Eio.Buf_read.take_all)
      with
      | Eio.Io _ -> Error (`Msg "unavailable")
    in
    match bytes with
    | Error (`Msg message) ->
      Eio.traceln "OChat resource %s: %s" name message;
      None
    | Ok bytes ->
      (match Asset.Source.of_bytes ~format:Svg bytes with
       | Error error ->
         Eio.traceln "OChat resource %s: %s" name (Error.to_string_hum error);
         None
       | Ok source -> Some (resource, source)))
;;

let empty = []

let register t ~app ~scope =
  let module Native_asset = Gpuio_eio.Asset in
  let open Bonsai.Effect.Let_syntax in
  let rec loop registered = function
    | [] -> return (List.rev registered)
    | (resource, source) :: rest ->
      let%bind result = Native_asset.register app ~scope source in
      (match result with
       | Ok asset -> loop ((resource, Native_asset.handle asset) :: registered) rest
       | Error error ->
         Eio.traceln
           "OChat could not register %s: %s"
           (resource_file resource)
           (Sexp.to_string_hum (Native_asset.Error.sexp_of_t error));
         loop registered rest)
  in
  let%map registrations = loop [] t in
  Eio.traceln "OChat Desktop resources: %d SVGs published" (List.length registrations);
  registrations
;;

let icon_style size extra =
  let length = Length.px_exn size in
  Style.create_exn ([ Style.Property.Width length; Height length; Shrink 0. ] @ extra)
;;

let icon_handle t name = List.Assoc.find t (Icon name) ~equal:equal_resource

let icon t name ~size ~color ?on_change () =
  let description = Image.Description.decorative in
  match icon_handle t name with
  | None -> View.row ~style:(icon_style size []) []
  | Some asset ->
    (match name with
     | Brand ->
       View.image
         ?on_change
         ~style:(icon_style size [])
         (Image.Config.create ~asset ~description ())
     | _ ->
       View.icon
         ?on_change
         ~style:(icon_style size [ Foreground color ])
         (Gpuio.Icon.Config.create ~asset ~description () |> Or_error.ok_exn))
;;

let toolbar_glyph t name ~fallback =
  let asset = List.Assoc.find t (Icon name) ~equal:equal_resource in
  let text = Avatar.Fallback.create fallback |> Or_error.ok_exn in
  let transparent = Color.rgba ~red:0 ~green:0 ~blue:0 ~alpha:0 |> Or_error.ok_exn in
  let foreground = Color.rgb_exn 0x858b9c in
  let style =
    icon_style
      16.
      [ Background (Background.solid transparent); Radius 0.; Border_width 0. ]
  in
  let fallback =
    View.text
      ~style:
        (Style.create_exn
           [ Font_size 20.; Font_weight 750; Foreground foreground; Text_align Center ])
      fallback
  in
  View.avatar_with_fallback
    ~style
    (Avatar.Config.create
       ?asset
       ~fit:Contain
       ~fallback:text
       ~description:Image.Description.decorative
       ())
    ~fallback
  |> Or_error.ok_exn
;;

let repl_glow t ~style =
  List.Assoc.find t Repl_glow ~equal:equal_resource
  |> Option.map ~f:(fun asset ->
    View.image
      ~style
      (Image.Config.create ~asset ~description:Image.Description.decorative ~fit:Fill ()))
;;

let collection_layers t ~style =
  List.Assoc.find t Collection_layers ~equal:equal_resource
  |> Option.map ~f:(fun asset ->
    View.icon
      ~style
      (Gpuio.Icon.Config.create ~asset ~description:Image.Description.decorative ()
       |> Or_error.ok_exn))
;;

let manage_header_dots t ~style =
  List.Assoc.find t Manage_header_dots ~equal:equal_resource
  |> Option.map ~f:(fun asset ->
    View.image
      ~style
      (Image.Config.create ~asset ~description:Image.Description.decorative ~fit:Fill ()))
;;
