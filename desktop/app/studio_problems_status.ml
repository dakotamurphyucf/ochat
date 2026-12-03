open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
module Theme = Desktop_theme
module Analysis = Studio_analysis
module Service = Analysis.Service
module A = Agent_protocol.Authoring
module Position = Chatml_editor_position
module Locations = Studio_analysis_backend.Analysis_locations
module Dock = Studio_testing_native.Developer_dock

let px = Length.px_exn
let pc = Length.percent_exn
let key = Key.of_string_exn
let style = Style.create_exn
let rgb = Color.rgb_exn
let fill hex = Background (Background.solid (rgb hex))
let accent = rgb 0xffabaf
let problem_surface = 0x27272f
let transparent = Color.with_opacity accent 0. |> Or_error.ok_exn

let quick_fix_style =
  style
    [ Min_height (px 44.)
    ; Shrink 0.
    ; Radius 5.
    ; Padding_left (px 8.)
    ; Padding_right (px 8.)
    ; Border_width 1.
    ; Border_color transparent
    ; Background (Background.solid transparent)
    ; Align_items Center
    ; Justify_content Center
    ]
  |> fun style ->
  Style.with_state_exn style Hovered [ fill 0x393039 ]
  |> fun style ->
  Style.with_state_exn style Focused [ Border_width 2.; Border_color Theme.focus ]
;;

let describe_error (error : Agent_protocol.Error.t) =
  match error.code, A.Failure.classify error with
  | Conflict, _ -> "The saved source changed. Reopen it to refresh analysis."
  | _, Unauthorized -> "Analysis is unavailable for this account and source."
  | Resource_limit, _ -> "Analysis limit reached."
  | _, Environment_unavailable -> "Project environment unavailable."
  | _, _ -> "Host analysis unavailable for this source."
;;

let source_label source = A.Source.id source |> Chatml_source.Id.relative_path

let exact_label (location : Locations.exact) =
  let start = Position.Range.start location.utf16 in
  Printf.sprintf
    "%s · %d:%d"
    (source_label location.source)
    (Position.Position.line start + 1)
    (location.grapheme_column + 1)
;;

let native_label range =
  let module Range = A.Analysis.Byte_range in
  Printf.sprintf
    "%s · bytes %d–%d"
    (source_label (Range.source range))
    (Range.start_byte range)
    (Range.end_byte range)
;;

let site_label = function
  | None -> "Source location unavailable"
  | Some (site : Locations.site) ->
    (match site.attribution with
     | Exact location -> exact_label location
     | Exact_unavailable _ ->
       native_label site.native ^ " · Exact location unavailable in this editor"
     | Approximate range ->
       native_label site.native
       ^ " · Approximate declaration in "
       ^ source_label (A.Analysis.Byte_range.source range)
     | External { admitted = Some location; _ } -> "External · " ^ exact_label location
     | External { member; start_byte; end_byte; admitted = None; _ } ->
       Printf.sprintf "External · %s · bytes %d–%d" member start_byte end_byte)
;;

let origin = function
  | A.Analysis.Analyze.Parse { phase = Implementation; _ } -> "Parser"
  | Parse { phase = Interface; _ } -> "Interface parser"
  | Implementation _ -> "Type checker"
  | Companion _ -> "Companion check"
  | Host_requirements -> "Host requirements"
  | Dependency -> "Project dependency"
;;

let row
      ~actions
      ~receipt
      ~severity
      ~origin
      ~fidelity
      ~compact
      resources
      index
      (item : Service.diagnostic)
  =
  let message = A.Analysis.Diagnostic.message item.value in
  let evidence = site_label item.primary ^ " · " ^ origin in
  let exact =
    Option.bind item.primary ~f:(fun site ->
      match site.attribution with
      | Exact location | External { admitted = Some location; _ } -> Some location
      | _ -> None)
  in
  let reveal = Option.bind exact ~f:(Studio_problem_actions.reveal actions receipt) in
  let name =
    Printf.sprintf
      "%s · %s · %s · %s · Exact source location"
      (match severity with
       | `Error -> "Error"
       | `Unspecified -> "Diagnostic")
      message
      evidence
      fidelity
  in
  let fix =
    let open Option.Let_syntax in
    let%bind location = exact in
    let%bind repair = A.Analysis.Diagnostic.repair item.value in
    Studio_problem_actions.repair actions receipt location repair
  in
  let body =
    let icon, color =
      match severity with
      | `Error -> Resources.Icon.Circle_x, accent
      | `Unspecified -> Circle_alert, Theme.color Muted
    in
    View.row
      ~style:(style [ Grow 1.; Min_width (px 0.); Align_items Center; Gap (px 10.) ])
      ([ Resources.icon resources icon ~size:17. ~color ()
       ; View.column
           ~style:(style [ Grow 1.; Width (px 0.); Min_width (px 0.); Gap (px 3.) ])
           [ Theme.text ~size:13. ~weight:640 message
           ; Theme.mono ~size:11. ~weight:400 ~tone:Muted evidence
           ]
       ]
       @
       if compact || Option.is_none reveal
       then []
       else
         [ Resources.icon resources Arrow_right ~size:14. ~color:(Theme.color Muted) () ]
      )
  in
  let main =
    let props =
      [ Grow 1.; Width (px 0.); Min_height (px 54.); Padding (px 8.); Radius 5. ]
    in
    match reveal with
    | None -> View.column ~style:(style (Justify_content Center :: props)) [ body ]
    | Some on_click ->
      let style =
        style
          (Border_width 1.
           :: Border_color transparent
           :: Background (Background.solid transparent)
           :: props)
        |> fun style ->
        Style.with_state_exn style Hovered [ fill 0x30303a; Text_decoration Underline ]
        |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
      in
      View.button_with_content
        ~key:(key ("reveal-problem-" ^ Int.to_string index))
        ~style
        ~accessible_name:
          ("Reveal " ^ name ^ if Option.is_some fix then " · Quick fix available" else "")
        ~on_click
        body
      |> Or_error.ok_exn
  in
  let fix =
    Option.map fix ~f:(fun on_click ->
      View.button_with_content
        ~key:(key ("fix-problem-" ^ Int.to_string index))
        ~style:quick_fix_style
        ~accessible_name:("Quick fix · " ^ message)
        ~on_click
        (View.text
           ~style:(style [ Foreground accent; Font_size 12.; Font_weight 620 ])
           "Quick fix")
      |> Or_error.ok_exn)
  in
  let stripe =
    View.column
      ~style:
        (style
           [ Width (px 2.)
           ; Align_self Stretch
           ; Shrink 0.
           ; Top_left_radius 6.
           ; Bottom_left_radius 6.
           ; Background (Background.solid accent)
           ])
      []
  in
  View.row
    ~key:(key ("problem-" ^ Int.to_string index))
    ~style:
      (style
         [ Align_items Center
         ; Min_height (px 56.)
         ; Gap (px 2.)
         ; Padding_right (px 8.)
         ; Border_width 1.
         ; Border_left_width 0.
         ; Border_color (rgb 0x735c67)
         ; Radius 7.
         ; fill problem_surface
         ])
    (stripe :: main :: Option.to_list fix)
;;

type presentation =
  { caption : string
  ; environment : string option
  ; detail : string
  ; count : string option
  ; empty : bool
  ; rows : Workbench.action View.t list
  }

let info ?environment ?count ?(empty = false) ?(rows = []) caption detail =
  { caption; environment; detail; count; empty; rows }
;;

let scan_detail scan =
  let description =
    match A.Assistance.Lexical.Result.status scan with
    | Reached_eof -> "Lexical scan only"
    | Truncated { reason = Span_limit; _ } -> "Lexical span limit"
    | Truncated _ -> "Partial lexical scan only"
  in
  match List.length (A.Assistance.Lexical.Result.issues scan) with
  | 0 -> description
  | count -> Printf.sprintf "%s · %d lexical issues" description count
;;

let highlight_note receipt =
  match Analysis.highlights receipt, Analysis.classified_highlights receipt with
  | Plain_at_limit, _ -> " · Plain text at highlight limit"
  | Unavailable, _ -> " · Lexical highlighting unavailable"
  | Colored { partial = true; _ }, _
  | _, Some (Colored { partial = true; _ } | Plain_at_limit | Unavailable) ->
    " · Partial highlighting"
  | Colored { partial = false; _ }, (None | Some (Colored { partial = false; _ })) -> ""
;;

let describe state ~actions ~compact resources =
  match state with
  | Analysis.Idle -> info "Draft analysis" "Analysis is paused for this source."
  | Updating -> info "Draft analysis" "Updating analysis…"
  | Refreshing -> info "Draft analysis" "Refreshing stale evidence…"
  | Unavailable { code = Resource_limit; _ } ->
    info "Analysis limit reached" "Plain text · No current highlighting or diagnostics"
  | Unavailable error -> info "Host analysis unavailable" (describe_error error)
  | Ready receipt ->
    let result = Analysis.result receipt in
    let highlight_note = highlight_note receipt in
    (match result.evidence with
     | Service.Scanned (scan, None) ->
       info "Draft analysis" (scan_detail scan ^ highlight_note)
     | Scanned (scan, Some error) ->
       info (describe_error error) (scan_detail scan ^ highlight_note)
     | Checked (Unavailable { reason; _ }, _) ->
       let reason =
         match reason with
         | Document_basis | No_checked_closure -> "No checked project"
         | No_selected_script -> "Script selection unavailable"
         | Ambiguous_script_id -> "Script selection is ambiguous"
         | No_validated_project -> "Project environment unavailable"
         | Incomplete_or_malformed_document -> "Incomplete or malformed ChatMD"
         | Dynamic_only_source -> "Script source requires runtime evaluation"
         | Unsupported_target -> "Analysis unavailable for this target"
       in
       let detail =
         Option.value_map
           result.lexical
           ~default:"No compiler evidence for this source."
           ~f:scan_detail
       in
       info reason (detail ^ highlight_note)
     | Checked
         ( (( Complete { capture; truncated_diagnostics; _ }
            | Failed { capture; truncated_diagnostics; _ } ) as checked)
         , diagnostics ) ->
       let environment = A.Analysis.Capture.environment capture in
       let count = List.length diagnostics in
       let clipped = truncated_diagnostics || count > 16 in
       let safe_empty =
         match checked with
         | Complete _ -> count = 0 && not clipped
         | _ -> false
       in
       let observed = Int.to_string count ^ if clipped then "+" else "" in
       let detail =
         if clipped
         then " · Clipped diagnostics"
         else if count = 0 && not safe_empty
         then " · No displayable diagnostics"
         else ""
       in
       let severity, origin, fidelity =
         match checked with
         | Failed { phase; _ } -> `Error, origin phase, "Syntax-only evidence"
         | Complete _ -> `Unspecified, "Compiler", "Checked"
         | Unavailable _ -> `Unspecified, "Compiler", "Unavailable"
       in
       let rows =
         List.take diagnostics 16
         |> List.mapi
              ~f:(row ~actions ~receipt ~severity ~origin ~fidelity ~compact resources)
       in
       let prefix =
         Option.value_map result.provisional ~default:"" ~f:(fun _ ->
           "Provisional prefix · ")
       in
       info
         ~environment
         ~count:observed
         ~empty:safe_empty
         ~rows
         "Draft analysis"
         (prefix ^ fidelity ^ detail ^ highlight_note))
;;

let render state ~actions ~expanded ~toggle ~width ~window_height resources =
  let compact = Float.(width <= 510.) in
  let presentation = describe state ~actions ~compact resources in
  let inset = if compact then 10. else 14. in
  let caption =
    View.row
      ~style:
        (style
           [ Min_height (px 43.)
           ; Align_items Center
           ; Gap (px 8.)
           ; Padding_left (px inset)
           ; Padding_right (px inset)
           ; Shrink 0.
           ])
      ([ Resources.icon resources Activity ~size:15. ~color:(Theme.color Muted) ()
       ; Theme.text ~size:12. ~weight:620 presentation.caption
       ]
       @ Option.to_list
           (Option.map presentation.environment ~f:(fun name ->
              View.column
                ~style:
                  (style
                     [ Padding (px 4.)
                     ; Radius 5.
                     ; Border_width 1.
                     ; Border_color (rgb 0x3b4150)
                     ; fill 0x242834
                     ])
                [ Theme.mono ~size:11. name ]))
       @ [ View.column
             ~style:(style [ Grow 1.; Width (px 0.); Align_items End ])
             [ Theme.text ~size:12. ~tone:Muted presentation.detail ]
         ])
  in
  let rows =
    if presentation.empty
    then
      [ View.row
          ~style:(style [ Align_items Center; Gap (px 8.); Min_height (px 40.) ])
          [ Resources.icon
              resources
              Circle_check
              ~size:15.
              ~color:(Theme.color Success)
              ()
          ; Theme.text ~size:13. "No matching diagnostics in this draft"
          ]
      ]
    else presentation.rows
  in
  let content =
    View.column
      ~key:(key "studio-problem-evidence")
      ~style:(style [ Grow 1.; Min_height (px 0.); Width (pc 100.); fill 0x161820 ])
      [ caption
      ; View.column
          ~style:
            (style
               [ Grow 1.
               ; Min_height (px 0.)
               ; Overflow_y Scroll
               ; Padding_left (px inset)
               ; Padding_right (px inset)
               ; Padding_bottom (px 10.)
               ; Gap (px 7.)
               ])
          rows
      ]
  in
  Dock.render_with_count
    ~problems_count:presentation.count
    ~selected:Problems
    ~expanded
    ~width
    ~window_height
    ~available:(Dock.Panel.equal Problems)
    ~content
    ~resources
    ~on_select:(fun _ -> if expanded then Bonsai.Effect.Ignore else toggle ())
    ~on_toggle:toggle
;;
