open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
module Cont = Bonsai.Cont
module Var = Cont.Expert.Var
module Effect = Bonsai.Effect
module Native_input = Gpuio_eio.Text_input
module Scope = Gpuio_eio.Scope
module P = Agent_protocol
module Dock = Studio_testing_dock
module Access = Dock.Access
module Model = Dock.Model
module Service = Dock.Service
module Inputs = Studio_testing_inputs
module Studio = Desktop_studio
module Theme = Desktop_theme
module Testing = Studio_testing_native.Testing_view
module Receipt = Studio_trace.Trace_receipt

type plans =
  { access : Access.t
  ; fixture : (string * Service.Plan.t) option
  ; live : (string * Inputs.Live_target.t * Service.Plan.t) option
  }

type setup_mode =
  | Fixture
  | Live of
      { mutable catalog : (Inputs.Catalog.t, string) result option
      ; mutable prompt : P.Prompt.t option
      ; mutable target : Inputs.Live_target.t option
      }

type form =
  { access : Access.t
  ; initial : string
  ; mode : setup_mode
  ; mutable issue : string option
  ; mutable revision : int
  }

type state =
  { studio : Studio.t
  ; dock : Dock.t
  ; changed : int Var.t
  ; mutable plans : plans option
  ; mutable form : form option
  ; mutable receipt : (Access.t * Service.Receipt_link.t) option
  }

type t =
  { state : state
  ; input : Native_input.t
  }

let changed t = Var.set t.changed (Var.get t.changed + 1)
let px = Length.px_exn
let key = Key.of_string_exn
let style = Style.create_exn
let button = Studio_widgets.button

let current_plans t access =
  Option.filter t.plans ~f:(fun plans -> Access.same_capture plans.access access)
;;

let live_target t access =
  Option.bind (current_plans t.state access) ~f:(fun plans ->
    Option.map plans.live ~f:(fun (_, target, _) -> target))
;;

let receipts t =
  Result.ok (Studio.testing_access t.state.studio)
  |> Option.value_map ~default:[] ~f:(fun access -> Receipt.testing access.service)
;;

let close_review t =
  Effect.Many
    [ Dock.dismiss_live t.state.dock
    ; Effect.of_thunk (fun () ->
        t.state.form <- None;
        t.state.receipt <- None;
        changed t.state)
    ]
;;

let form_current t form ~visible =
  visible () && form.access.current () && Option.exists t.form ~f:(phys_equal form)
;;

let open_setup t access mode ~visible =
  Effect.of_thunk (fun () ->
    if visible () && access.Access.current ()
    then (
      let previous = current_plans t access in
      let form =
        match mode with
        | Model.Mode.Check -> None
        | Fixture ->
          let initial =
            Option.bind previous ~f:(fun plans -> Option.map plans.fixture ~f:fst)
          in
          Some
            { access
            ; initial = Option.value initial ~default:""
            ; mode = Fixture
            ; issue = None
            ; revision = 0
            }
        | Live ->
          let initial, prompt, target =
            match Option.bind previous ~f:(fun plans -> plans.live) with
            | None -> "", None, None
            | Some (initial, target, _) ->
              initial, Some (Inputs.Live_target.prompt target), Some target
          in
          Some
            { access
            ; initial
            ; mode = Live { catalog = None; prompt; target }
            ; issue = None
            ; revision = 0
            }
      in
      t.form <- form;
      changed t;
      match form with
      | Some ({ mode = Live live; _ } as form) ->
        let f () =
          let open Result.Let_syntax in
          let%bind () = access.verify () in
          Inputs.Catalog.read access.connection
        in
        let finish result =
          if form_current t form ~visible
          then (
            live.catalog <- Some result;
            (match result, live.target with
             | Ok catalog, Some target ->
               let prompt = Inputs.Live_target.prompt target in
               live.target
               <- List.find
                    (Inputs.Catalog.targets catalog prompt.id)
                    ~f:(Inputs.Live_target.equal target);
               live.prompt
               <- Option.bind live.target ~f:(fun target ->
                    Some (Inputs.Live_target.prompt target))
             | Error _, _ ->
               live.target <- None;
               live.prompt <- None
             | Ok _, None -> ());
            changed t)
        in
        (match
           Scope.start access.scope ~f ~on_result:(fun outcome ->
             Effect.of_thunk (fun () ->
               let failure = "Live targets are unavailable on the selected runtime." in
               let result =
                 Result.map outcome ~f:(Result.map_error ~f:(fun _ -> failure))
                 |> Result.map_error ~f:(fun _ -> failure)
                 |> Result.join
               in
               finish result))
         with
         | Ok _ -> ()
         | Error _ -> finish (Error "Reading the selected host catalog could not start."))
      | Some { mode = Fixture; _ } | None -> ()))
;;

let configure t form text =
  let state = t.state in
  let access = form.access in
  let current =
    Option.value
      (current_plans state access)
      ~default:{ access; fixture = None; live = None }
  in
  let open Result.Let_syntax in
  match form.mode with
  | Fixture ->
    let%map plan = Inputs.fixture access.connection text in
    { current with fixture = Some (text, plan) }
  | Live { target = Some target; _ } ->
    let%map plan = Inputs.live access.connection target text in
    { current with live = Some (text, target, plan) }
  | Live { target = None; _ } ->
    Error (P.Error.invalid_request "Select a prompt and workspace.")
;;

let form_sheet t form ~compact ~visible resources =
  let state = t.state in
  let live =
    match form.mode with
    | Fixture -> false
    | Live _ -> true
  in
  let change f =
    Effect.of_thunk (fun () ->
      if form_current state form ~visible
      then (
        f ();
        form.revision <- form.revision + 1;
        form.issue <- None;
        changed state))
  in
  let choose_targets =
    match form.mode with
    | Fixture -> []
    | Live { catalog = None; _ } ->
      [ Theme.text "Reading this runtime’s prompts and workspaces…" ]
    | Live { catalog = Some (Error message); _ } -> [ Theme.text ~tone:Attention message ]
    | Live ({ catalog = Some (Ok catalog); _ } as live) ->
      let prompts = Inputs.Catalog.prompts catalog in
      let targets =
        Option.value_map live.prompt ~default:[] ~f:(fun prompt ->
          Inputs.Catalog.targets catalog prompt.id)
      in
      if List.is_empty prompts
      then
        [ Theme.text
            ~tone:Attention
            "This runtime has no available Live prompt and workspace pair."
        ]
      else
        [ Studio_widgets.choice
            ~label:"Live prompt"
            ~values:(List.map prompts ~f:(fun prompt -> prompt.name, prompt))
            ~selected:
              (Studio_widgets.selected_index prompts live.prompt (fun a b ->
                 P.Id.Prompt_definition.equal a.id b.id))
            ~changed:(fun prompt ->
              change (fun () ->
                live.prompt <- Some prompt;
                live.target <- None))
        ]
        @
        if List.is_empty targets
        then []
        else
          [ Studio_widgets.choice
              ~label:"Live workspace"
              ~values:
                (List.map targets ~f:(fun target ->
                   (Inputs.Live_target.workspace target).name, target))
              ~selected:
                (Studio_widgets.selected_index
                   targets
                   live.target
                   Inputs.Live_target.equal)
              ~changed:(fun target -> change (fun () -> live.target <- Some target))
          ]
  in
  let issue message =
    form.issue <- Some message;
    changed state
  in
  let confirm () =
    Effect.bind
      (Effect.of_thunk (fun () -> form.revision))
      ~f:(fun revision ->
        Effect.bind (Native_input.read_snapshot t.input) ~f:(fun result ->
          Effect.bind
            (Effect.of_thunk (fun () ->
               if
                 not (form_current state form ~visible && Int.equal revision form.revision)
               then false
               else (
                 match result with
                 | Error _ ->
                   issue "The execution input could not be read.";
                   false
                 | Ok snapshot ->
                   if Option.is_some (Text_input.Snapshot.composition snapshot)
                   then (
                     issue "Finish composing the input before applying it.";
                     false)
                   else (
                     match configure t form (Text_input.Snapshot.text snapshot) with
                     | Error error ->
                       issue error.message;
                       false
                     | Ok plans ->
                       state.plans <- Some plans;
                       state.form <- None;
                       changed state;
                       true))))
            ~f:(function
              | true -> Dock.dismiss_live state.dock
              | false -> Effect.Ignore)))
  in
  let description =
    if live
    then "Enter the JSON value to pass to the selected capture."
    else
      {|Enter an object such as {"input": null}. Add "fixtures" for expected tool calls.|}
  in
  let content =
    View.column
      ~style:(style [ Gap (px 8.) ])
      (choose_targets
       @ [ Theme.text ~size:12. ~tone:Muted description
         ; Native_input.view
             t.input
             ~initial_text:form.initial
             ~style:(New_session.input_style ~compact)
             ~on_event:(function
             | Text_input.Event.Changed _ -> change (fun () -> ())
             | _ -> Effect.Ignore)
         ]
       @ Option.to_list (Option.map form.issue ~f:(Theme.text ~size:12. ~tone:Attention))
      )
  in
  let confirm_enabled =
    match form.mode with
    | Fixture | Live { target = Some _; _ } -> true
    | Live _ -> false
  in
  Confirmation_sheet.create_with_content
    ~key:(key "studio-testing-input")
    ~title:(if live then "Configure Live" else "Configure fixture")
    ~leading:(Studio_widgets.sheet_glyph ~form:true resources Flask_conical)
    ~width:440.
    ~content
    ~cancel:(fun () -> change (fun () -> state.form <- None))
    ~confirm_label:"Apply input"
    ~confirm
    ~confirm_enabled
    ~destructive:false
    ~compact
    ()
;;

let render t ?focus_request ~width ~visible ~on_trace resources =
  let state = t.state in
  let shown_source = Studio.view state.studio in
  let source_action f = Studio.act state.studio shown_source f in
  let setup = Studio.testing_setup state.studio in
  let access = Studio.testing_access state.studio in
  let plans = Option.bind (Result.ok access) ~f:(current_plans state) in
  let fixture = Option.bind plans ~f:(fun plans -> Option.map plans.fixture ~f:snd) in
  let live =
    Option.bind plans ~f:(fun plans ->
      Option.map plans.live ~f:(fun (_, _, plan) -> plan))
  in
  let model = Dock.view state.dock ~access ~fixture ~live in
  let compact = Float.(width <= 570.) in
  let setup_action =
    match access, Model.admission model, Model.mode model with
    | Ok access, Capture _, ((Fixture | Live) as mode) when Model.mode_allowed model mode
      ->
      let label =
        if Model.Mode.equal mode Fixture then "Configure fixture…" else "Configure Live…"
      in
      Some
        (button ~compact ~kind:Quiet label (fun () ->
           open_setup state access mode ~visible))
    | _ -> None
  in
  let source_controls =
    match Model.admission model with
    | Capture _ -> []
    | Unavailable _ ->
      let root_id_equal (a : Studio.Read.Root.t) (b : Studio.Read.Root.t) =
        P.Id.Authoring_root.equal a.id b.id
      in
      (if List.is_empty setup.roots || Option.is_none setup.saved_copy
       then []
       else
         [ Studio_widgets.choice
             ~label:"Testing source root"
             ~values:(List.map setup.roots ~f:(fun root -> root.display_name, root))
             ~selected:
               (Studio_widgets.selected_index
                  setup.roots
                  setup.selected_root
                  root_id_equal)
             ~changed:(fun root ->
               source_action (fun () -> Studio.choose_testing_root state.studio root))
         ])
      @ Option.to_list
          (Option.map setup.saved_copy ~f:(fun id ->
             button
               ~compact
               ~enabled:(setup.can_prepare && Option.is_some setup.selected_root)
               "Verify saved capture"
               (fun () -> source_action (fun () -> Studio.prepare_saved state.studio id))))
      @ (if setup.can_reconnect
         then
           [ button ~compact "Reconnect Testing" (fun () ->
               source_action (fun () -> Studio.reconnect_testing state.studio))
           ]
         else [])
      @ Option.to_list (Option.map setup.notice ~f:(Theme.text ~size:12. ~tone:Muted))
  in
  let source_actions =
    List.map setup.source_actions ~f:(fun action ->
      let label =
        match action with
        | Studio.Use_saved_capture -> "Use saved capture"
        | Use_published_capture -> "Use published capture"
        | Open_published_capture -> "Open published bundle"
      in
      button ~compact label (fun () ->
        source_action (fun () -> Studio.select_testing_source state.studio action)))
  in
  let configure =
    match source_controls @ source_actions @ Option.to_list setup_action with
    | [] -> None
    | controls -> Some (View.row ~style:(style [ Wrap Wrap; Gap (px 6.) ]) controls)
  in
  let host_name id =
    Option.bind (Result.ok access) ~f:(fun access ->
      let origin = Service.receipt_origin access.service in
      Option.some_if (P.Id.Server.equal id origin.server_id) access.host_name)
  in
  let live_names prompt workspace =
    let open Option.Let_syntax in
    let%bind access = Result.ok access in
    let%bind target = live_target t access in
    let prompt_row = Inputs.Live_target.prompt target in
    let workspace_row = Inputs.Live_target.workspace target in
    Option.some_if
      (P.Id.Prompt_definition.equal prompt prompt_row.id
       && P.Id.Workspace_definition.equal workspace workspace_row.id)
      (prompt_row.name, workspace_row.name)
  in
  let receipt_action link =
    if
      P.Developer_common.Kind.equal
        (Service.Attempt.kind (Service.Receipt_link.attempt link))
        Check
    then Testing.Receipt_action.Receipt
    else if
      List.exists (Studio.trace_receipts state.studio) ~f:(fun receipt ->
        Receipt.matches_testing_link receipt link)
    then Trace
    else Unavailable
  in
  let on_action action =
    match access with
    | Error _ -> Effect.Ignore
    | Ok access ->
      let selection_current () =
        Option.equal phys_equal plans (current_plans state access)
        && Option.exists
             (Result.ok (Studio.testing_access state.studio))
             ~f:(fun current ->
               Access.same_capture access current
               && Bool.equal access.draft_edits_excluded current.draft_edits_excluded)
      in
      let verify_live =
        match action with
        | Model.Confirm_live _ ->
          let selected =
            Option.bind plans ~f:(fun plans ->
              Option.map plans.live ~f:(fun (_, target, _) -> target))
          in
          Some
            (fun () ->
              match selected with
              | Some target -> Inputs.Live_target.verify target access.connection
              | None -> Error (P.Error.invalid_request "Select the reviewed Live target."))
        | _ -> None
      in
      Dock.act
        state.dock
        access
        ~shown:model
        ~visible
        ~selection_current
        ~verify_live
        ~on_receipt:(fun link ->
          match receipt_action link with
          | Testing.Receipt_action.Receipt ->
            Effect.of_thunk (fun () ->
              state.receipt <- Some (access, link);
              changed state)
          | Trace -> on_trace link
          | Unavailable -> Effect.Ignore)
        action
  in
  let receipt =
    let open Option.Let_syntax in
    let%bind access, link = state.receipt in
    let%map () = Option.some_if (visible () && Dock.receipt_current access link) () in
    let id = Service.Receipt_link.command_id link |> P.Developer_command_id.to_string in
    let basis =
      (Service.Attempt.capture (Service.Receipt_link.attempt link)).basis
      |> Chatml_source.Digest.to_hex
    in
    let content =
      View.column
        ~style:(style [ Gap (px 7.) ])
        [ Theme.text ~size:12. ("Receipt " ^ id)
        ; Theme.text ~size:12. ("Captured revision " ^ basis)
        ]
    in
    Confirmation_sheet.create_with_content
      ~key:(key "studio-testing-receipt")
      ~title:"Check receipt"
      ~width:420.
      ~content
      ~cancel:(fun () -> close_review t)
      ~confirm_label:"Done"
      ~confirm:(fun () -> close_review t)
      ~confirm_enabled:true
      ~destructive:false
      ~compact
      ()
  in
  let form =
    Option.filter state.form ~f:(fun form -> form_current state form ~visible)
    |> Option.map ~f:(fun form -> form_sheet t form ~compact ~visible resources)
  in
  View.column
    ~style:(style [ Grow 1.; Min_height (px 0.); Min_width (px 0.) ])
    (Testing.render
       ?configure
       ?focus_request
       ~live_names
       model
       ~resources
       ~compact
       ~host_name
       ~receipt_action
       ~on_action
     :: (Option.to_list form @ Option.to_list receipt))
;;

let component studio ~window graph =
  let config =
    Text_input.Config.create
      ~mode:Multiline
      ~label:"Execution input JSON"
      ~min_rows:3
      ~max_rows:6
      ~submit_on_enter:false
      ()
    |> Or_error.ok_exn
  in
  let input = Native_input.create window ~config:(Cont.return config) graph in
  let state =
    { studio
    ; dock = Dock.create ()
    ; changed = Var.create 0
    ; plans = None
    ; form = None
    ; receipt = None
    }
  in
  let open Cont.Let_syntax in
  let%arr input = input
  and _changes = Var.value state.changed
  and _dock = Dock.changes state.dock in
  { state; input }
;;
