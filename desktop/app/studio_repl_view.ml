open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Cont = Bonsai.Cont
module Var = Cont.Expert.Var
module Effect = Bonsai.Effect
module Scope = Gpuio_eio.Scope
module Studio = Desktop_studio
module Access = Studio.Repl_access
module Service = Access.Service
module Capture = Service.Capture
module Native = Studio_repl_native.Repl_workspace
module Transcript = Studio_repl.Repl_transcript
module Receipt = Studio_trace.Trace_receipt
module Catalog = Studio_testing_inputs.Catalog
module Target = Studio_testing_inputs.Live_target
module P = Agent_protocol
module Theme = Ochat_desktop_ui.Desktop_theme
open Studio_widgets

let css = Style.create_exn
let px = Length.px_exn

type candidate =
  { access : Access.t
  ; capture : Capture.t
  }

type picker =
  { candidate : candidate
  ; mutable catalog : (Catalog.t, string) result option
  ; mutable prompt : P.Prompt.t option
  ; mutable target : Target.t option
  }

type state =
  { studio : Studio.t
  ; changes : int Var.t
  ; mutable picker : picker option
  ; mutable release : Studio.repl_retirement option
  ; mutable selected : (candidate * Target.t) option
  }

type t =
  { state : state
  ; workspace : Native.t
  }

let changed t = Var.update t.changes ~f:Int.succ
let workspace t = t.workspace

let candidate (access : Access.t) =
  if Service.can_create access.service
  then Option.map access.capture ~f:(fun capture -> { access; capture })
  else None
;;

let same_candidate a b =
  phys_equal a.access.connection b.access.connection
  && phys_equal a.access.service b.access.service
  && Capture.equal a.capture b.capture
;;

let current_candidate t =
  Result.ok (Studio.repl_access t.studio) |> Option.bind ~f:candidate
;;

let current t expected =
  expected.access.current ()
  && Option.exists (current_candidate t) ~f:(same_candidate expected)
;;

let selected t = Option.filter t.selected ~f:(fun (candidate, _) -> current t candidate)
let ids target = (Target.prompt target).id, (Target.workspace target).id

let selection t =
  Option.map (selected t) ~f:(fun (candidate, target) ->
    let prompt, workspace = ids target in
    Service.Selection.create candidate.capture ~prompt ~workspace)
;;

let native_access t =
  Result.map (Studio.repl_access t.studio) ~f:(fun access ->
    let perform action =
      match (action : Service.Action.t) with
      | Submit _ | Run_task _ | Reset _ | Close _ -> Access.perform access action
      | Create selection ->
        let invalid () =
          Error (P.Error.invalid_request "Select the current REPL target.")
        in
        (match selected t with
         | Some (candidate, target)
           when phys_equal candidate.access.connection access.connection
                && Service.Selection.uses_capture selection candidate.capture ->
           let prompt, workspace = ids target in
           let reviewed () =
             Option.exists (selected t) ~f:(fun (current, reviewed) ->
               same_candidate candidate current && Target.equal target reviewed)
           in
           if not (Service.Selection.uses_target selection ~prompt ~workspace)
           then invalid ()
           else
             let open Result.Let_syntax in
             let%bind () = access.verify () in
             let%bind () = if reviewed () then Ok () else invalid () in
             let%bind () =
               Target.verify ~description:"REPL target" target access.connection
             in
             Access.perform access ~admit:reviewed action
         | Some _ | None -> invalid ())
    in
    Native.Access.create
      ~service:access.service
      ~current:access.current
      ~verify:access.verify
      ~perform)
;;

let component studio ~window graph =
  let state =
    { studio; changes = Var.create 0; picker = None; release = None; selected = None }
  in
  let sources = Studio.changes studio in
  let changes = Var.value state.changes in
  let selection =
    let open Cont.Let_syntax in
    let%arr _sources = sources
    and _changes = changes in
    selection state
  in
  let workspace =
    Native.create_retained
      ~window
      ~access:(fun () -> native_access state)
      ~offline:(fun () -> Option.map (Studio.repl_offline studio) ~f:fst)
      ~changes:sources
      ~selected:selection
      graph
  in
  let open Cont.Let_syntax in
  let%arr workspace = workspace
  and _changes = changes in
  { state; workspace }
;;

let picker_current t picker =
  Option.exists t.picker ~f:(phys_equal picker) && current t picker.candidate
;;

let dismiss (t : t) =
  Effect.of_thunk (fun () ->
    t.state.picker <- None;
    t.state.release <- None;
    changed t.state)
;;

let open_picker t candidate =
  Effect.of_thunk (fun () ->
    if current t candidate
    then (
      let picker = { candidate; catalog = None; prompt = None; target = None } in
      t.picker <- Some picker;
      changed t;
      let on_result result =
        Effect.of_thunk (fun () ->
          if picker_current t picker
          then (
            picker.catalog
            <- Some
                 (match result with
                  | Ok (Ok catalog) -> Ok catalog
                  | Ok (Error error) -> Error error.P.Error.message
                  | Error error -> Error (Error.to_string_hum error));
            changed t))
      in
      match
        Scope.start
          candidate.access.scope
          ~f:(fun () ->
            let open Result.Let_syntax in
            let%bind () = candidate.access.verify () in
            if current t candidate
            then Catalog.read candidate.access.connection
            else Error (P.Error.invalid_request "The REPL capture changed."))
          ~on_result
      with
      | Ok _ -> ()
      | Error error ->
        picker.catalog <- Some (Error (Error.to_string_hum error));
        changed t))
;;

let target_form t picker ~compact ~resources =
  let state = t.state in
  let update f =
    Effect.of_thunk (fun () ->
      if picker_current state picker
      then (
        f ();
        changed state))
  in
  let label text = Theme.text ~size:12. ~tone:Muted text in
  let controls =
    match picker.catalog with
    | None -> [ label "Reading this runtime’s prompts and workspaces…" ]
    | Some (Error message) -> [ Theme.text ~tone:Attention message ]
    | Some (Ok catalog) ->
      let prompts = Catalog.prompts catalog in
      if List.is_empty prompts
      then [ label "This runtime has no available REPL prompt and workspace pair." ]
      else (
        let workspaces =
          Option.value_map picker.prompt ~default:[] ~f:(fun prompt ->
            Catalog.targets catalog prompt.id)
        in
        choice
          ~label:"REPL prompt"
          ~values:(List.map prompts ~f:(fun prompt -> prompt.name, prompt))
          ~selected:
            (selected_index prompts picker.prompt (fun a b ->
               P.Id.Prompt_definition.equal a.id b.id))
          ~changed:(fun prompt ->
            update (fun () ->
              picker.prompt <- Some prompt;
              picker.target <- None))
        ::
        (if List.is_empty workspaces
         then []
         else
           [ choice
               ~label:"REPL workspace"
               ~values:
                 (List.map workspaces ~f:(fun target ->
                    (Target.workspace target).name, target))
               ~selected:(selected_index workspaces picker.target Target.equal)
               ~changed:(fun target -> update (fun () -> picker.target <- Some target))
           ]))
  in
  let accept () =
    update (fun () ->
      state.selected
      <- Option.map picker.target ~f:(fun target -> picker.candidate, target);
      state.picker <- None)
  in
  Confirmation_sheet.create_with_content
    ~key:(Key.of_string_exn "studio-repl-target")
    ~title:"Choose REPL target"
    ~leading:(sheet_glyph ~form:true resources Terminal)
    ~width:420.
    ~content:(View.column ~style:(css [ Gap (px 8.) ]) controls)
    ~cancel:(fun () -> dismiss t)
    ~confirm_label:"Use target"
    ~confirm:accept
    ~confirm_enabled:(Option.is_some picker.target)
    ~destructive:false
    ~compact
    ()
;;

let release_current state retirement =
  Option.exists state.release ~f:(phys_equal retirement)
  && Option.exists (Studio.repl_retirement state.studio) ~f:(phys_equal retirement)
;;

let release_form t retirement ~compact =
  let state = t.state in
  let available () =
    release_current state retirement && Studio.can_release_repl state.studio retirement
  in
  let confirm () =
    let open Effect.Let_syntax in
    let%bind released =
      Effect.of_thunk (fun () ->
        if available () && Studio.release_repl state.studio retirement
        then (
          state.selected <- None;
          state.release <- None;
          changed state;
          true)
        else false)
    in
    if released then Native.discard_retired_draft t.workspace else Effect.Ignore
  in
  let content =
    Theme.text
      ~size:13.
      ~tone:Secondary
      "Release local access and discard the unsent draft. The old runtime may still have \
       this console or unfinished work. OChat cannot verify its closure."
  in
  Confirmation_sheet.create_with_content
    ~key:(Key.of_string_exn "studio-repl-release-retired")
    ~title:"Release retired console?"
    ~appearance:Compact_decision
    ~width:416.
    ~content
    ~cancel:(fun () -> dismiss t)
    ~confirm_label:"Release local access"
    ~confirm
    ~confirm_enabled:(available ())
    ~destructive:true
    ~compact
    ()
;;

let overlay t ~width ~resources =
  let compact = Float.(width <= 570.) in
  match Option.filter t.state.release ~f:(release_current t.state) with
  | Some release -> Some (release_form t release ~compact)
  | None ->
    Option.filter t.state.picker ~f:(picker_current t.state)
    |> Option.map ~f:(target_form t ~compact ~resources)
;;

let setup t access ~width =
  let state = t.state in
  let studio = state.studio in
  let setup = Studio.repl_setup studio in
  let compact = Float.(width <= 570.) in
  let button = button ~compact in
  let root =
    match setup.roots, setup.saved_copy with
    | [], _ | _, None -> []
    | roots, Some id ->
      let same (a : Studio.Read.Root.t) (b : Studio.Read.Root.t) =
        P.Id.Authoring_root.equal a.id b.id
      in
      [ choice
          ~label:"REPL source root"
          ~values:(List.map roots ~f:(fun root -> root.display_name, root))
          ~selected:(selected_index roots setup.selected_root same)
          ~changed:(Studio.choose_testing_root studio)
      ; button
          ~enabled:(setup.can_prepare && Option.is_some setup.selected_root)
          "Verify saved capture"
          (fun () -> Studio.prepare_saved studio id)
      ]
  in
  let target =
    Option.value_map (Option.bind access ~f:candidate) ~default:[] ~f:(fun candidate ->
      button "Choose REPL target…" (fun () -> open_picker state candidate)
      :: Option.value_map (selected state) ~default:[] ~f:(fun (_, target) ->
        [ Theme.text
            ~size:12.
            ~tone:Muted
            (sprintf
               "Prompt %s · Workspace %s"
               (Target.prompt target).name
               (Target.workspace target).name)
        ]))
  in
  let sources =
    List.map setup.source_actions ~f:(fun action ->
      let label =
        match action with
        | Studio.Use_saved_capture -> "Use saved capture"
        | Use_published_capture -> "Use published capture"
        | Open_published_capture -> "Open published bundle"
      in
      button label (fun () -> Studio.select_testing_source studio action))
  in
  let reconnect =
    if setup.can_reconnect
    then [ button "Reconnect REPL" (fun () -> Studio.reconnect_repl studio) ]
    else []
  in
  let prepare =
    match access with
    | Some access when Option.is_some access.capture -> []
    | _ -> root
  in
  match prepare @ sources @ target @ reconnect with
  | [] -> None
  | views -> Some (View.row ~style:(css [ Wrap Wrap; Gap (px 6.) ]) views)
;;

let retired_setup t retirement ~width =
  let state = t.state in
  let enabled = Studio.can_release_repl state.studio retirement in
  let open_release () =
    Effect.of_thunk (fun () ->
      if Studio.can_release_repl state.studio retirement
      then (
        state.picker <- None;
        state.release <- Some retirement;
        changed state))
  in
  View.column
    ~style:(css [ Gap (px 6.) ])
    [ Theme.text
        ~size:12.
        ~tone:Secondary
        (if enabled
         then "The original runtime approval was retired."
         else "Local custody is full. The original console is still retained.")
    ; button
        ~compact:Float.(width <= 570.)
        ~enabled
        "Release retired console…"
        open_release
    ]
;;

let receipt t target =
  let open Option.Let_syntax in
  let%bind access = Result.ok (Studio.repl_access t.state.studio) in
  let%bind () =
    Option.some_if (access.current () && Service.authorized access.service) ()
  in
  let snapshot = Service.snapshot access.service in
  let%bind locator =
    match (target : Native.trace_target) with
    | Statement entry ->
      let%bind instance = Service.Snapshot.instance snapshot in
      let wire = Service.Instance.wire instance in
      let%map () =
        Option.some_if
          (Transcript.has_entry (Service.Snapshot.transcript snapshot) entry)
          ()
      in
      Receipt.Wire.Locator.Repl_statement
        { instance = Service.Wire.View.instance wire
        ; epoch = Transcript.Entry.epoch entry
        ; key = Transcript.Entry.key entry
        }
    | Task reference ->
      let%map task =
        List.find (Service.Snapshot.tasks snapshot) ~f:(fun task ->
          Transcript.Task.equal reference (Service.Task.reference task))
      in
      let view = Service.Task.view task in
      let owner = Service.Wire.Task_view.owner view in
      Receipt.Wire.Locator.Repl_task
        (P.Developer_common.Lookup.create
           ~run_id:owner.run_id
           ~key:(Service.Wire.Task_view.key view))
  in
  List.find (Receipt.repl access.service) ~f:(fun receipt ->
    Receipt.Wire.Locator.equal locator (Receipt.locator receipt))
;;

let render ?(on_trace = fun _ -> Effect.Ignore) t ~width ~window_height ~resources =
  let access = Studio.repl_access t.state.studio |> Result.ok in
  let capture =
    Option.bind access ~f:(fun access -> Option.map access.capture ~f:Capture.summary)
  in
  let named_service =
    match access with
    | Some access -> Some (access.service, access.host_name)
    | None -> Studio.repl_offline t.state.studio
  in
  let host_name id =
    Option.value_map
      named_service
      ~default:(P.Id.Server.to_string id)
      ~f:(fun (service, name) ->
        if P.Id.Server.equal id (Service.receipt_origin service).server_id
        then name
        else P.Id.Server.to_string id)
  in
  let trace target =
    Option.map (receipt t target) ~f:(fun shown () ->
      match receipt t target with
      | Some current when Receipt.equal current shown -> on_trace current
      | Some _ | None -> Effect.Ignore)
  in
  Native.render_console
    ?capture
    ?setup:
      (match Studio.repl_retirement t.state.studio with
       | Some retirement -> Some (retired_setup t retirement ~width)
       | None -> setup t access ~width)
    ~trace
    t.workspace
    ~width
    ~window_height
    ~resources
    ~host_name
;;
