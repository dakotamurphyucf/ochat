open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
module Theme = Desktop_theme
module Analysis = Studio_analysis
module Service = Analysis.Service
module A = Agent_protocol.Authoring
module Position = Chatml_editor_position

let px = Length.px_exn
let key = Key.of_string_exn
let style = Style.create_exn
let fill hex = Background (Background.solid (Color.rgb_exn hex))
let accent = Color.rgb_exn 0xf6b17c

let describe_error (error : Agent_protocol.Error.t) =
  match error.code, A.Failure.classify error with
  | Conflict, _ -> "The saved source changed. Reopen it to refresh analysis."
  | _, Unauthorized -> "Analysis is unavailable for this account and source."
  | Resource_limit, _ -> "The source exceeds an analysis limit."
  | _, Environment_unavailable -> "This Project environment is unavailable."
  | _, _ -> "Analysis is unavailable for this source."
;;

let describe_evidence = function
  | Service.Scanned scan ->
    let issues = A.Assistance.Lexical.Result.issues scan in
    let description =
      match A.Assistance.Lexical.Result.status scan with
      | Reached_eof -> "Lexical scan only"
      | Truncated _ -> "Partial lexical scan only"
    in
    Printf.sprintf "%s · %d lexical issues" description (List.length issues), []
  | Checked (answer, diagnostics) ->
    (match answer with
     | Unavailable _ -> "A semantic check is unavailable for this source.", []
     | Complete { truncated_diagnostics; _ } | Failed { truncated_diagnostics; _ } ->
       let count = List.length diagnostics in
       let more = truncated_diagnostics || count > 16 in
       let text =
         if count = 0
         then (
           match answer with
           | Complete _ when not more -> "No diagnostics"
           | _ -> "Analysis returned no displayable diagnostics")
         else
           Printf.sprintf
             "%d%s %s"
             count
             (if more then "+" else "")
             (if count = 1 && not more then "diagnostic" else "diagnostics")
       in
       text, List.take diagnostics 16)
;;

let status = function
  | Analysis.Idle -> "", []
  | Updating -> "Updating analysis…", []
  | Unavailable error -> describe_error error, []
  | Ready receipt -> describe_evidence (Analysis.result receipt).evidence
;;

let site_label (site : Studio_analysis_backend.Analysis_locations.site) =
  let module L = Studio_analysis_backend.Analysis_locations in
  let exact (loc : L.exact) =
    let name = A.Source.id loc.source |> Chatml_source.Id.relative_path in
    let start = Position.Range.start loc.utf16 in
    Printf.sprintf
      "%s · %d:%d"
      name
      (Position.Position.line start + 1)
      (Position.Position.column start + 1)
  in
  match site.attribution with
  | Exact location -> exact location
  | Exact_unavailable _ -> "Source location unavailable"
  | Approximate _ -> "Approximate declaration"
  | External { admitted = Some location; _ } -> "External · " ^ exact location
  | External { member; admitted = None; _ } -> "External · " ^ member
;;

let diagnostic (diagnostic : Service.diagnostic) =
  View.column
    ~style:
      (style
         [ Align_self Stretch
         ; Gap (px 3.)
         ; Padding_left (px 10.)
         ; Padding_right (px 10.)
         ; Padding_top (px 7.)
         ; Padding_bottom (px 7.)
         ; Border_left_width 2.
         ; Border_color accent
         ; fill 0x26252e
         ; Radius 6.
         ])
    (Theme.text ~size:12. ~tone:Primary (A.Analysis.Diagnostic.message diagnostic.value)
     :: Option.to_list
          (Option.map diagnostic.primary ~f:(fun site ->
             Theme.text ~size:11. ~tone:Muted (site_label site))))
;;

let render state ~expanded ~toggle ~width resources =
  match state with
  | Analysis.Idle -> None
  | _ ->
    let description, diagnostics = status state in
    let inset = if Float.(width <= 510.) then 8. else 12. in
    let toolbar =
      View.row
        ~key:(key "studio-problems-strip")
        ~style:
          (style
             [ Align_items Center
             ; Gap (px 9.)
             ; Min_height (px 41.)
             ; Padding_left (px inset)
             ; Padding_right (px inset)
             ; Border_top_width 1.
             ; Border_color (Color.rgb_exn 0x363849)
             ; fill 0x1c202a
             ])
        [ Resources.icon resources Circle_alert ~size:15. ~color:accent ()
        ; View.button
            ~key:(key "studio-problems-toggle")
            ~style:(Theme.button_style ~kind:Quiet ~compact:true)
            ~accessible_name:(if expanded then "Hide Problems" else "Open Problems")
            ~on_click:toggle
            "Problems"
        ; View.column
            ~style:(style [ Grow 1.; Min_width (px 0.) ])
            [ Theme.text ~tone:Muted ~size:11. description ]
        ]
    in
    let rows =
      if expanded && not (List.is_empty diagnostics)
      then
        [ View.column
            ~key:(key "studio-problems-rows")
            ~style:(style [ Max_height (px 166.); Overflow_y Scroll; Shrink 1. ])
            [ View.column
                ~style:
                  (style
                     [ Gap (px 6.)
                     ; Padding_left (px inset)
                     ; Padding_right (px inset)
                     ; Padding_top (px 6.)
                     ; Padding_bottom (px 6.)
                     ])
                (List.map diagnostics ~f:diagnostic)
            ]
        ]
      else []
    in
    Some
      (View.column
         ~key:(key "studio-problems")
         ~style:(style [ Shrink 0.; fill 0x191c25 ])
         (toolbar :: rows))
;;
