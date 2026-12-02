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
    | Circle_alert
    | Flask_conical
    | Activity
    | Terminal
    | Circle_check
    | Circle_x
    | Circle_minus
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
    | Circle_alert -> "circle-alert.svg"
    | Flask_conical -> "flask-conical.svg"
    | Activity -> "activity.svg"
    | Terminal -> "terminal.svg"
    | Circle_check -> "circle-check.svg"
    | Circle_x -> "circle-x.svg"
    | Circle_minus -> "circle-minus.svg"
  ;;
end

type t = (Icon.t * Asset.Source.t) list
type registered = (Icon.t * Asset.Handle.t) list

let load root =
  List.filter_map Icon.all ~f:(fun icon ->
    let file = Eio.Path.(root / Icon.file icon) in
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
      Eio.traceln "OChat resource %s: %s" (Icon.file icon) message;
      None
    | Ok bytes ->
      (match Asset.Source.of_bytes ~format:Svg bytes with
       | Error error ->
         Eio.traceln "OChat resource %s: %s" (Icon.file icon) (Error.to_string_hum error);
         None
       | Ok source -> Some (icon, source)))
;;

let empty = []

let register t ~app ~scope =
  let module Native_asset = Gpuio_eio.Asset in
  let open Bonsai.Effect.Let_syntax in
  let rec loop registered = function
    | [] -> return (List.rev registered)
    | (icon, source) :: rest ->
      let%bind result = Native_asset.register app ~scope source in
      (match result with
       | Ok asset -> loop ((icon, Native_asset.handle asset) :: registered) rest
       | Error error ->
         Eio.traceln
           "OChat could not register %s: %s"
           (Icon.file icon)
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

let icon t name ~size ~color ?on_change () =
  let description = Image.Description.decorative in
  match List.Assoc.find t name ~equal:Icon.equal with
  | None -> View.row ~style:(icon_style size []) []
  | Some asset ->
    (match name with
     | Brand ->
       View.image
         ?on_change
         ~style:(icon_style size [])
         (Image.Config.create ~asset ~description ())
     | Bot
     | Close
     | User_round
     | Sessions
     | Sidebar
     | Search
     | Workspace
     | Messages
     | Runtime
     | Circle_alert
     | Flask_conical
     | Activity
     | Terminal
     | Circle_check
     | Circle_x
     | Circle_minus ->
       View.icon
         ?on_change
         ~style:(icon_style size [ Foreground color ])
         (Gpuio.Icon.Config.create ~asset ~description () |> Or_error.ok_exn))
;;

let toolbar_glyph t name ~fallback =
  let asset = List.Assoc.find t name ~equal:Icon.equal in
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
