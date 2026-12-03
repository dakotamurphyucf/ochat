open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Theme = Desktop_theme
module Model = Desktop_goals
module Form = Model.Form
module P = Agent_protocol
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Input = Gpuio_eio.Text_input

let key = Key.of_string_exn
let px = Length.px_exn
let style = Style.create_exn
let label text = Theme.text ~size:13. ~weight:600 text

type field =
  { kind : Form.field
  ; label : string
  ; text : string
  ; multiline : bool
  }

let fields form =
  match Form.fields form with
  | Create { objective; criteria; turns } ->
    [ { kind = Objective; label = "Objective"; text = objective; multiline = true }
    ; { kind = Criteria
      ; label = Desktop_goal_intent.criteria_label
      ; text = criteria
      ; multiline = true
      }
    ; { kind = Turns; label = "Maximum admitted turns"; text = turns; multiline = false }
    ]
  | Start { input } ->
    [ { kind = Work_input; label = "Input"; text = input; multiline = true } ]
  | Input { text; _ } ->
    [ { kind = Work_input; label = "Input"; text; multiline = true } ]
  | Resume -> []
;;

let config ~first ~form field =
  Text_input.Config.create
    ~mode:(if field.multiline then Multiline else Single_line)
    ~label:field.label
    ~auto_focus:first
    ~submit_on_enter:false
    ~min_rows:(if field.multiline then 3 else 1)
    ~max_rows:(if field.multiline then 5 else 1)
    ~read_only:(Form.submitting form)
    ()
  |> Or_error.ok_exn
;;

let capture model access form fields =
  let rec read = function
    | [] -> Effect.of_thunk (fun () -> Model.submit model access form)
    | ((field : field), editor) :: rest ->
      Effect.bind (Input.command editor Text_input.Command.Read_snapshot) ~f:(function
        | Ok snapshot when Option.is_none (Text_input.Snapshot.composition snapshot) ->
          Effect.bind
            (Effect.of_thunk (fun () ->
               Model.edit model access form field.kind (Text_input.Snapshot.text snapshot)))
            ~f:(fun () -> read rest)
        | Ok _ | Error _ -> Effect.Ignore)
  in
  read fields
;;

let field model access form ~compact (field, editor) =
  let appearance = New_session.input_style ~compact in
  let appearance =
    if field.multiline
    then Style.merge [ appearance; style [ Min_height (px 91.) ] ]
    else appearance
  in
  View.column
    ~style:(style [ Gap (px 7.); Min_width (px 0.) ])
    [ label field.label
    ; Input.view editor ~initial_text:field.text ~style:appearance ~on_event:(function
        | Text_input.Event.Changed snapshot
          when Option.is_none (Text_input.Snapshot.composition snapshot) ->
          Effect.of_thunk (fun () ->
            Model.edit model access form field.kind (Text_input.Snapshot.text snapshot))
        | Changed _ | Submitted _ | Search_changed _ -> Effect.Ignore)
    ]
;;

let facts mounted form =
  let (view : P.Goal_query.View.t), row = Form.subject form in
  let line value = Theme.mono ~size:12. ~tone:Secondary value in
  let session = P.Session_ref.session_id view.session |> P.Id.Session.to_string in
  let rows =
    [ label "Target"
    ; Theme.text ~size:12. ~tone:Secondary (Desktop_conversation.host_name mounted)
    ; line session
    ]
  in
  let row_facts =
    Option.value_map row ~default:[] ~f:(fun (row : P.Goal_query.View.row) ->
      let source =
        row.goal.source.observer.script_id
        ^ " · installation "
        ^ Int64.to_string row.goal.source.installation_epoch
      in
      let run =
        match row.run, Form.fields form with
        | Observed { run_id; _ }, (Resume | Input _) ->
          [ label "Existing Run"; line (P.Id.Run.to_string run_id) ]
        | _ -> []
      in
      [ label "Pinned source"; line source ]
      @ run
      @ Option.to_list
          (Option.map (P.Goal.Budget.admitted_turns row.goal.budget) ~f:(fun limit ->
             let turns =
               Option.map row.accounting ~f:(fun (account : P.Goal_query.Accounting.t) ->
                 Int64.max 0L Int64.(limit - account.admitted.turns))
             in
             Theme.text
               ~size:12.
               ~tone:Secondary
               (match turns with
                | Some remaining -> sprintf "%Ld admitted turns remaining" remaining
                | None -> sprintf "%Ld maximum admitted turns · usage unavailable" limit))))
  in
  View.column
    ~style:
      (style
         [ Gap (px 5.)
         ; Padding (px 8.)
         ; Min_width (px 0.)
         ; Background (Background.solid Theme.canvas)
         ; Radius 7.
         ; Border_width 1.
         ; Border_color Theme.line
         ])
    (rows @ row_facts)
;;

let render mounted model access form editors ~resources ~compact =
  let title, subtitle, confirm_label =
    match Form.fields form with
    | Create _ ->
      "Create session goal", "Save an objective and budget for managed work.", "Save goal"
    | Start _ ->
      ( "Start goal work"
      , "Admit a Workflow Run against this session’s pinned source and the current Goal \
         budget."
      , "Start workflow" )
    | Resume ->
      ( "Resume goal"
      , "Re-enable this Goal and continue its existing Run when its authored wake is \
         ready."
      , "Resume run" )
    | Input _ -> "Resume goal work", "Supply input to the same waiting Run.", "Resume run"
  in
  let summary =
    match Form.fields form with
    | Create _ -> []
    | Start _ | Resume -> [ facts mounted form ]
    | Input { reason; _ } ->
      [ facts mounted form
      ; Theme.text ~size:12. ~tone:Attention (P.Goal.Reason.to_string reason)
      ]
  in
  let fields =
    List.filter_mapi (fields form) ~f:(fun i field ->
      Option.map (Map.find editors i) ~f:(fun input -> field, input))
  in
  let feedback =
    match Form.issue form with
    | Some message -> [ Theme.text ~size:12. ~tone:Attention message ]
    | None
      when (not (Form.submitting form)) && not (Model.current_basis model access form) ->
      [ Theme.text
          ~size:12.
          ~tone:Attention
          "The Goal, Run or selected source changed. Close this sheet and review the \
           current state."
      ]
    | None -> []
  in
  let expected_fields =
    match Form.fields form with
    | Create _ -> 3
    | Start _ | Input _ -> 1
    | Resume -> 0
  in
  Confirmation_sheet.create_with_content
    ~key:(key ("session-goal-" ^ Form.Id.to_string (Form.id form)))
    ~title
    ~standard:true
    ~subtitle
    ~leading:
      (Resources.icon
         resources
         Inspector_target
         ~size:22.
         ~color:(Theme.color Attention)
         ())
    ~width:510.
    ~body_max_height:(if compact then 417. else 450.)
    ~content:
      (View.column
         ~style:(style [ Gap (px (if compact then 14. else 17.)); Min_width (px 0.) ])
         (summary @ List.map fields ~f:(field model access form ~compact) @ feedback))
    ~cancel:(fun () -> Effect.of_thunk (fun () -> Model.dismiss model access form))
    ~focus_cancel:(Int.equal expected_fields 0)
    ~confirm_label:(if Form.submitting form then "Submitting…" else confirm_label)
    ~confirm:(fun () -> capture model access form fields)
    ~confirm_enabled:
      (List.length fields = expected_fields && Model.can_submit model access form)
    ~destructive:false
    ~compact
    ()
;;

let component state ~window ~changes graph =
  let open Cont.Let_syntax in
  let mounted =
    let%arr _revision = changes in
    Option.bind (Desktop_state.mounted state) ~f:(fun mounted ->
      let model, access = Desktop_conversation.goals mounted in
      Option.map (Model.form model access) ~f:(fun form -> mounted, model, access, form))
  in
  let forms =
    let%arr mounted = mounted in
    match mounted with
    | None -> Map.empty (module Form.Id)
    | Some ((_, _, _, form) as item) -> Map.singleton (module Form.Id) (Form.id form) item
  in
  let editors =
    Cont.assoc
      (module Form.Id)
      forms
      ~f:(fun _id item graph ->
        let fields =
          let%arr _, _, _, form = item
          and _revision = changes in
          fields form
          |> List.mapi ~f:(fun i field -> i, (form, field))
          |> Map.of_alist_exn (module Int)
        in
        Cont.assoc
          (module Int)
          fields
          ~f:(fun i pair graph ->
            let config =
              let%arr form, field = pair
              and i = i
              and _revision = changes in
              config ~first:(Int.equal i 0) ~form field
            in
            Input.create window ~config graph)
          graph)
      graph
  in
  let%arr mounted = mounted
  and editors = editors in
  fun ~compact ~resources ->
    Option.bind mounted ~f:(fun (mounted, model, access, form) ->
      Option.map
        (Map.find editors (Form.id form))
        ~f:(fun editors -> render mounted model access form editors ~resources ~compact))
;;
