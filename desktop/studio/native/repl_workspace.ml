open! Core
open Gpuio
module Service = Studio_repl.Repl_service
module Transcript = Studio_repl.Repl_transcript
module Wire = Service.Wire
module Input = Gpuio_eio.Text_input
module Native_input = Gpuio.Text_input
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Bonsai = Bonsai.Cont
module Effect = Bonsai.Effect
module Theme = Ochat_desktop_ui.Desktop_theme
module Layout = Ochat_desktop_ui.Workbench.Layout
module Resources = Ochat_desktop_ui.Resources
module Dock = Studio_testing_native.Developer_dock
module Dock_style = Studio_testing_native.Dock_style

type action = unit Effect.t

type trace_target = Repl_view.trace_target =
  | Statement of Transcript.Entry.t
  | Task of Transcript.Task.t

module Access = struct
  type t =
    { service : Service.t
    ; current : unit -> bool
    ; verify : unit -> (unit, Agent_protocol.Error.t) result
    ; perform :
        Service.Action.t -> (Service.acknowledgement, Agent_protocol.Error.t) result
    }

  let create ~service ~current ~verify ~perform = { service; current; verify; perform }

  let unavailable message =
    Agent_protocol.Error.create Interrupted ~message ~retryable:true ()
  ;;

  let use t f =
    let open Result.Let_syntax in
    let check () =
      if t.current ()
      then Ok ()
      else Error (unavailable "The Studio REPL binding changed.")
    in
    let%bind () = check () in
    let%bind () = t.verify () in
    let%bind () = check () in
    f t.service
  ;;
end

type assistance =
  | None_open
  | Type of string
  | Suggestions of Repl_composer.t * string list

type local =
  { snapshot : Service.Snapshot.t
  ; service : Service.t option
  ; placement : Repl_placement.t
  ; has_tab : bool
  ; has_draft : bool
    (* The native composer keeps its draft and history after its first use,
     including when a temporary authority fence hides the instance. *)
  ; retain_composer : bool
  ; draft_generation : int
  ; working : bool
  ; notice : string option
  ; assistance : assistance
  ; viewport : Virtual_list.Viewport.t option
  ; reading_anchor : (Key.t * float) option
  ; scroll : Virtual_list.Scroll_request.t option
  ; scroll_serial : int64
  ; focus_serial : int
  ; focus_header : bool
  }

type owner =
  { access : unit -> (Access.t, string) result
  ; offline : unit -> Service.t option
  ; scope : Scope.t
  ; state : local Bonsai.Expert.Var.t
  ; mutable command : Scope.Task.t option
  ; mutable command_generation : unit ref
  ; mutable draft : Native_input.Submission.t option
  ; mutable auxiliary : Scope.Task.t option
  ; mutable watcher : Scope.Task.t option
  }

type t =
  { owner : owner
  ; local : local
  ; selected : Service.Selection.t option
  ; input : Input.t
  }

let current owner = Bonsai.Expert.Var.get owner.state
let update owner ~f = Bonsai.Expert.Var.update owner.state ~f

let retained_row snapshot key =
  Transcript.entries (Service.Snapshot.transcript snapshot)
  |> List.exists ~f:(fun entry ->
    Transcript.Entry.key entry
    |> Agent_protocol.Idempotency_key.to_string
    |> Key.of_string_exn
    |> Key.equal key)
;;

let reading_anchor local =
  match local.reading_anchor, local.viewport with
  | Some _, _ -> local.reading_anchor
  | None, Some viewport when not viewport.at_end -> viewport.anchor
  | None, (None | Some _) -> None
;;

let snapshot access offline =
  match access () with
  | Ok (current : Access.t) -> Some current.service, Service.snapshot current.service
  | Error message ->
    (match offline () with
     | Some service -> Some service, Service.snapshot service
     | None -> None, Service.Snapshot.unavailable message)
;;

let refresh owner =
  let service, snapshot = snapshot owner.access owner.offline in
  update owner ~f:(fun local ->
    let local =
      { local with
        retain_composer =
          local.retain_composer || Option.is_some (Service.Snapshot.instance snapshot)
      }
    in
    match
      Service.Snapshot.withheld local.snapshot, Service.Snapshot.withheld snapshot
    with
    | _, Some _ ->
      { local with
        snapshot
      ; service
      ; assistance = None_open
      ; reading_anchor = reading_anchor local
      ; viewport = None
      ; scroll = None
      }
    | Some _, None ->
      let anchor =
        Option.filter local.reading_anchor ~f:(fun (key, _) -> retained_row snapshot key)
      in
      let scroll_serial = Int64.succ local.scroll_serial in
      let scroll =
        Option.map anchor ~f:(fun (key, offset) ->
          Virtual_list.Scroll_request.to_row ~serial:scroll_serial ~offset key
          |> Or_error.ok_exn)
      in
      { local with snapshot; service; reading_anchor = anchor; scroll_serial; scroll }
    | None, None when Option.equal phys_equal service local.service ->
      { local with snapshot; service }
    | None, None ->
      { local with
        snapshot
      ; service
      ; assistance = None_open
      ; reading_anchor = None
      ; viewport = None
      ; scroll = None
      })
;;

let report owner notice = update owner ~f:(fun local -> { local with notice })

let focus owner =
  let _, snapshot = snapshot owner.access owner.offline in
  let focus_header =
    not
      (Service.Snapshot.online snapshot
       && Option.is_some (Service.Snapshot.instance snapshot))
  in
  update owner ~f:(fun local ->
    { local with focus_serial = local.focus_serial + 1; focus_header })
;;

let ok = Or_error.ok_exn
let ignore_reply action = Effect.map action ~f:ignore

let yield_error owner error =
  report owner (Some (Transcript.preview error.Service.Protocol.Error.message))
;;

let native_error owner error =
  let text =
    match (error : Native_input.Command_error.t) with
    | Composing ->
      "Finish composition or press Escape before submitting or moving the REPL"
    | Stale_revision | Stale_editor -> "The draft changed before this action could apply"
    | Not_mounted
    | Closed
    | Invalid_selection
    | Limit_exceeded
    | Busy
    | Native_failure
    | Invalid_text
    | Focus_blocked
    | Search_unavailable
    | Stale_search
    | Not_editable -> "This native draft action is unavailable"
  in
  report owner (Some text)
;;

let with_access owner f =
  match owner.access () with
  | Ok access -> f access
  | Error message -> Effect.of_thunk (fun () -> report owner (Some message))
;;

let start owner f ~finish =
  match Scope.start owner.scope ~f ~on_result:finish with
  | Ok task -> Some task
  | Error error ->
    report owner (Some (Transcript.preview (Error.to_string_hum error)));
    None
;;

let update_working owner working = update owner ~f:(fun local -> { local with working })

let cancel_command owner =
  owner.command_generation <- ref ();
  Option.iter owner.command ~f:Scope.Task.cancel;
  owner.command <- None;
  update_working owner false
;;

let finish_command owner input (access : Access.t) result =
  owner.command <- None;
  update_working owner false;
  refresh owner;
  match access.current (), result with
  | false, _ -> Effect.Ignore
  | true, Error error ->
    yield_error owner error;
    Effect.Ignore
  | true, Ok acknowledgement ->
    let previous = owner.draft in
    owner.draft <- None;
    report owner None;
    (match acknowledgement, previous with
     | Service.Applied, _ -> Effect.Ignore
     | Statement { clear_draft = true }, Some sent ->
       Effect.map (Input.clear_if_unchanged input sent) ~f:(function
         | Error Stale_revision
           when Option.is_some
                  (Service.Snapshot.continuation (Service.snapshot access.service)) ->
           report
             owner
             (Some
                "The previous line was accepted. Review the next line or reset the REPL.")
         | Ok _ | Error _ -> ())
     | Statement _, _ -> Effect.Ignore)
;;

let launch owner input access ?draft ?(replace_draft = true) command =
  if Option.is_some owner.command
  then Effect.Ignore
  else (
    let generation = ref () in
    owner.command_generation <- generation;
    if replace_draft then owner.draft <- draft;
    update_working owner true;
    report owner None;
    owner.command
    <- start owner command ~finish:(fun received ->
         let open Effect.Let_syntax in
         let%bind current =
           Effect.of_thunk (fun () -> phys_equal generation owner.command_generation)
         in
         if current
         then finish_command owner input access (ok received)
         else Effect.Ignore);
    if Option.is_none owner.command then update_working owner false;
    Effect.Ignore)
;;

let submit owner input submission =
  let local = current owner in
  match owner.access () with
  | Ok access when Repl_placement.visible local.placement ->
    let current = Service.snapshot access.service in
    let source = Native_input.Submission.text submission in
    (match Service.Snapshot.instance current, Service.Snapshot.operation current with
     | Some instance, Idle when not (String.is_empty (String.strip source)) ->
       launch owner input access ~draft:submission (fun () ->
         access.perform (Submit { instance; source }))
     | _ -> Effect.Ignore)
  | _ -> Effect.Ignore
;;

let auxiliary owner access producer consume =
  if Option.is_none owner.auxiliary
  then (
    let generation = (current owner).draft_generation in
    owner.auxiliary
    <- start owner producer ~finish:(fun result ->
         let open Effect.Let_syntax in
         let%bind result =
           Effect.of_thunk (fun () ->
             if Int.equal generation (current owner).draft_generation
             then (
               owner.auxiliary <- None;
               match access.Access.current (), result with
               | false, _ -> None
               | true, Error error ->
                 report owner (Some (Transcript.preview (Error.to_string_hum error)));
                 None
               | true, Ok result -> Some result)
             else None)
         in
         Option.value_map result ~default:Effect.Ignore ~f:consume));
  Effect.Ignore
;;

let change_placement owner to_ =
  update owner ~f:(fun local ->
    let reading_anchor =
      reading_anchor local
      |> Option.filter ~f:(fun (key, _) ->
        Option.is_some (Service.Snapshot.withheld local.snapshot)
        || retained_row local.snapshot key)
    in
    let scroll_serial, scroll =
      match reading_anchor, Repl_placement.visible to_ with
      | Some (key, offset), true
        when Option.is_none (Service.Snapshot.withheld local.snapshot) ->
        let serial = Int64.succ local.scroll_serial in
        serial, Some (Virtual_list.Scroll_request.to_row ~serial ~offset key |> ok)
      | _ -> local.scroll_serial, local.scroll
    in
    { local with
      placement = to_
    ; has_tab =
        (match to_ with
         | Editor_tab | Expanded Tab -> true
         | Docked | Expanded Dock | Hidden -> local.has_tab)
    ; reading_anchor
    ; scroll_serial
    ; scroll
    ; notice = None
    });
  if Repl_placement.visible to_ then focus owner
;;

let move owner input to_ =
  let open Effect.Let_syntax in
  let local = current owner in
  if Repl_placement.equal local.placement to_
  then Effect.Ignore
  else if not (Repl_placement.visible local.placement)
  then Effect.of_thunk (fun () -> change_placement owner to_)
  else (
    let%bind snapshot = Input.read_snapshot input in
    Effect.of_thunk (fun () ->
      if Repl_placement.equal local.placement (current owner).placement
      then (
        match snapshot with
        | Error (Not_mounted | Stale_editor)
          when Option.is_none (Service.Snapshot.instance local.snapshot) ->
          change_placement owner to_
        | Error error -> native_error owner error
        | Ok snapshot ->
          if Option.is_some (Native_input.Snapshot.composition snapshot)
          then native_error owner Composing
          else change_placement owner to_)))
;;

let inspect owner entry =
  with_access owner (fun access ->
    auxiliary
      owner
      access
      (fun () ->
         Access.use access (fun service ->
           Service.inspect service entry ~statement_index:0 ~selector:Expression))
      (function
        | Error error -> Effect.of_thunk (fun () -> yield_error owner error)
        | Ok inspection ->
          Effect.of_thunk (fun () ->
            let rendered = Wire.Type_inspection.rendered inspection in
            let text =
              Wire.Submission.Rendered_type.text rendered |> Transcript.preview
            in
            update owner ~f:(fun local -> { local with assistance = Type text }))))
;;

let complete owner input =
  let open Effect.Let_syntax in
  let%bind result = Input.read_snapshot input in
  match result with
  | Error error -> Effect.of_thunk (fun () -> native_error owner error)
  | Ok snapshot ->
    (match
       Repl_composer.site snapshot, Service.Snapshot.instance (current owner).snapshot
     with
     | Some site, Some instance ->
       with_access owner (fun access ->
         auxiliary
           owner
           access
           (fun () ->
              Access.use access (fun service ->
                Service.complete
                  service
                  ~instance
                  ~path:(Repl_composer.path site)
                  ~prefix:(Repl_composer.prefix site)))
           (function
             | Error error -> Effect.of_thunk (fun () -> yield_error owner error)
             | Ok page ->
               let%bind current = Input.read_snapshot input in
               Effect.of_thunk (fun () ->
                 if
                   access.current ()
                   && Result.ok current |> Option.exists ~f:(Repl_composer.unchanged site)
                 then
                   update owner ~f:(fun local ->
                     { local with
                       assistance = Suggestions (site, Wire.Completion_page.names page)
                     }))))
     | _ ->
       Effect.of_thunk (fun () ->
         report owner (Some "Place the caret after an identifier")))
;;

let accept_completion owner input name =
  let open Effect.Let_syntax in
  match (current owner).assistance with
  | Suggestions (site, names) when List.mem names name ~equal:String.equal ->
    let%bind result = Repl_composer.apply site ~input ~name in
    Effect.of_thunk (fun () ->
      (match result with
       | Ok _ -> ()
       | Error error -> native_error owner error);
      update owner ~f:(fun local -> { local with assistance = None_open });
      focus owner)
  | None_open | Type _ | Suggestions _ -> Effect.Ignore
;;

let show_latest owner =
  update owner ~f:(fun local ->
    let serial = Int64.succ local.scroll_serial in
    { local with
      scroll_serial = serial
    ; reading_anchor = None
    ; scroll = Some (Virtual_list.Scroll_request.to_end ~serial () |> ok)
    })
;;

let dispatch t (action : Repl_view.action) =
  let owner = t.owner in
  let perform action =
    with_access owner (fun access ->
      launch owner t.input access (fun () -> access.perform action))
  in
  let cancellation cancel =
    with_access owner (fun access ->
      auxiliary
        owner
        access
        (fun () ->
           Access.use access (fun service -> cancel service ~observed:t.local.snapshot))
        (fun result ->
           Effect.of_thunk (fun () ->
             match result with
             | Ok () -> report owner None
             | Error error -> yield_error owner error)))
  in
  match action with
  | Move to_ -> move owner t.input to_
  | Close_tab ->
    (match (current owner).placement with
     | Hidden | Docked ->
       Effect.of_thunk (fun () ->
         update owner ~f:(fun local -> { local with has_tab = false }))
     | Editor_tab | Expanded _ ->
       let open Effect.Let_syntax in
       let%bind () = move owner t.input Docked in
       Effect.of_thunk (fun () ->
         if Repl_placement.equal (current owner).placement Docked
         then update owner ~f:(fun local -> { local with has_tab = false })))
  | Create ->
    Option.value_map t.selected ~default:Effect.Ignore ~f:(fun selected ->
      perform (Create selected))
  | Close ->
    Option.value_map
      (Service.Snapshot.instance t.local.snapshot)
      ~default:Effect.Ignore
      ~f:(fun instance -> perform (Close instance))
  | Reset ->
    Option.value_map
      (Service.Snapshot.instance t.local.snapshot)
      ~default:Effect.Ignore
      ~f:(fun instance ->
        with_access owner (fun access ->
          let open Effect.Let_syntax in
          (* Restore focus on activation. A late reply has no focus authority. *)
          let%bind () =
            if
              Repl_placement.visible (current owner).placement
              && Option.is_none owner.command
            then ignore_reply (Input.focus t.input)
            else Effect.Ignore
          in
          if access.current ()
          then launch owner t.input access (fun () -> access.perform (Reset instance))
          else Effect.Ignore))
  | Run_task reference -> perform (Run_task reference)
  | Submit ->
    let open Effect.Let_syntax in
    let%bind result = Input.submit t.input in
    (match result with
     | Ok () -> Effect.Ignore
     | Error error -> Effect.of_thunk (fun () -> native_error owner error))
  | Retry ->
    with_access owner (fun access ->
      launch owner t.input access ~replace_draft:false (fun () ->
        Access.use access Service.retry))
  | Cancel_statement -> cancellation Service.cancel_statement
  | Cancel_task -> cancellation Service.cancel_task
  | Stop_waiting -> Effect.of_thunk (fun () -> cancel_command owner)
  | Inspect entry -> inspect owner entry
  | Complete -> complete owner t.input
  | Accept_completion name -> accept_completion owner t.input name
  | Show_latest -> Effect.of_thunk (fun () -> show_latest owner)
  | Transcript_viewport viewport ->
    Effect.of_thunk (fun () ->
      update owner ~f:(fun local ->
        if
          Option.is_some (Service.Snapshot.withheld local.snapshot)
          || Option.equal Virtual_list.Viewport.equal local.viewport (Some viewport)
        then local
        else
          { local with
            viewport = Some viewport
          ; reading_anchor = (if viewport.at_end then local.reading_anchor else None)
          }))
;;

let on_editor owner ~generation = function
  | Native_input.Event.Changed snapshot ->
    Effect.of_thunk (fun () ->
      let has_draft =
        not (String.is_empty (String.strip (Native_input.Snapshot.text snapshot)))
      in
      update owner ~f:(fun local ->
        if Int.equal generation local.draft_generation
        then (
          let assistance =
            match local.assistance with
            | Suggestions (site, _) when not (Repl_composer.unchanged site snapshot) ->
              None_open
            | assistance -> assistance
          in
          { local with has_draft; retain_composer = true; assistance })
        else local))
  | Submitted _ | Search_changed _ -> Effect.Ignore
;;

let create_workspace ~window ~access ~offline ~changes ~observe ~selected graph =
  let scope = App.Window.scope window in
  let service, initial_snapshot = snapshot access offline in
  let owner =
    { access
    ; offline
    ; scope
    ; state =
        Bonsai.Expert.Var.create
          { snapshot = initial_snapshot
          ; service
          ; placement = Hidden
          ; has_tab = false
          ; has_draft = false
          ; retain_composer = Option.is_some (Service.Snapshot.instance initial_snapshot)
          ; draft_generation = 0
          ; working = false
          ; notice = None
          ; assistance = None_open
          ; viewport = None
          ; reading_anchor = None
          ; scroll = None
          ; scroll_serial = 0L
          ; focus_serial = 0
          ; focus_header = false
          }
    ; command = None
    ; command_generation = ref ()
    ; draft = None
    ; auxiliary = None
    ; watcher = None
    }
  in
  let input_handle = ref None in
  let config =
    Native_input.Config.create
      ~mode:Single_line
      ~label:"ChatML expression"
      ~placeholder:"Enter ChatML"
      ~submit_on_enter:true
      ()
    |> ok
  in
  let on_submit =
    let open Bonsai.Let_syntax in
    let%arr local = Bonsai.Expert.Var.value owner.state in
    let generation = local.draft_generation in
    fun submission ->
      if Int.equal generation (current owner).draft_generation
      then
        Option.value_map !input_handle ~default:Effect.Ignore ~f:(fun input ->
          submit owner input submission)
      else Effect.Ignore
  in
  let input = Input.create window ~config:(Bonsai.return config) ~on_submit graph in
  let rec watch service previous =
    owner.watcher
    <- start
         owner
         (fun () -> Service.await_after service previous)
         ~finish:(fun result ->
           Effect.of_thunk (fun () ->
             ok result;
             refresh owner;
             watch service (Service.snapshot service)))
  in
  let open Bonsai.Let_syntax in
  let remember_input =
    Bonsai.return (fun input -> Effect.of_thunk (fun () -> input_handle := Some input))
  in
  Bonsai.Edge.on_change input ~equal:phys_equal ~callback:remember_input graph;
  let on_activate =
    Bonsai.return
      (Effect.of_thunk (fun () ->
         refresh owner;
         Option.iter observe ~f:(fun service -> watch service (Service.snapshot service))))
  in
  let on_deactivate =
    Bonsai.return
      (Effect.of_thunk (fun () ->
         Option.iter owner.watcher ~f:Scope.Task.cancel;
         owner.watcher <- None;
         input_handle := None))
  in
  Bonsai.Edge.lifecycle ~on_activate ~on_deactivate graph;
  Bonsai.Edge.on_change
    changes
    ~equal:Int.equal
    ~callback:(Bonsai.return (fun _ -> Effect.of_thunk (fun () -> refresh owner)))
    graph;
  let local = Bonsai.Expert.Var.value owner.state in
  let focus_serial =
    let%arr local = local in
    local.focus_serial
  in
  let on_focus =
    let%arr input = input in
    fun serial ->
      let _, snapshot = snapshot owner.access owner.offline in
      if
        serial > 0
        && Int.equal serial (current owner).focus_serial
        && (not (current owner).focus_header)
        && Service.Snapshot.online snapshot
        && Option.is_some (Service.Snapshot.instance snapshot)
      then ignore_reply (Input.focus input)
      else Effect.Ignore
  in
  Bonsai.Edge.on_change focus_serial ~equal:Int.equal ~callback:on_focus graph;
  let%arr local = local
  and input = input
  and selected = selected in
  { owner; local; selected; input }
;;

let create ~window ~service ~selected graph =
  let access =
    Access.create
      ~service
      ~current:(fun () -> true)
      ~verify:(fun () -> Ok ())
      ~perform:(Service.perform service)
  in
  create_workspace
    ~window
    ~access:(fun () -> Ok access)
    ~offline:(fun () -> None)
    ~changes:(Bonsai.return 0)
    ~observe:(Some service)
    ~selected
    graph
;;

let create_retained ~window ~access ~offline ~changes ~selected graph =
  create_workspace ~window ~access ~offline ~changes ~observe:None ~selected graph
;;

let placement t = t.local.placement
let current_placement t = (current t.owner).placement
let expanded t = Repl_placement.expanded t.local.placement
let has_tab t = t.local.has_tab
let place t placement = dispatch t (Move placement)
let request_focus t = Effect.of_thunk (fun () -> focus t.owner)
let close_tab t = dispatch t Close_tab

let discard_retired_draft t =
  Effect.of_thunk (fun () ->
    let owner = t.owner in
    cancel_command owner;
    Option.iter owner.auxiliary ~f:Scope.Task.cancel;
    owner.auxiliary <- None;
    owner.draft <- None;
    update owner ~f:(fun local ->
      { local with
        has_draft = false
      ; retain_composer = false
      ; assistance = None_open
      ; notice = None
      ; draft_generation = Int.succ local.draft_generation
      }))
;;

let composer_snapshot t =
  if Option.is_none (Service.Snapshot.withheld t.local.snapshot)
  then Input.snapshot t.input
  else None
;;

let transcript_viewport t =
  if Option.is_none (Service.Snapshot.withheld t.local.snapshot)
  then t.local.viewport
  else None
;;

let tabs t ~source_label ~resources =
  let choice id label = Choice.create ~id ~label () |> ok in
  let source = Choice.Id.of_string "source" |> ok in
  let repl = Choice.Id.of_string "repl" |> ok in
  let show_repl =
    match t.local.placement with
    | Editor_tab | Expanded _ -> true
    | Docked | Hidden -> false
  in
  let show_tab = t.local.has_tab || show_repl in
  let options =
    choice source source_label :: (if show_tab then [ choice repl "ChatML REPL" ] else [])
  in
  let selected = Some (if show_repl then repl else source) in
  let options = Choice.Collection.create options |> ok in
  let config =
    Choice.Config.create ~label:"Studio editor tabs" ~options ~selected () |> ok
  in
  let style = Style.create_exn in
  let px = Length.px_exn in
  let tab_style =
    style
      (Theme.text_style ~size:12. ~weight:525 ~tone:Secondary
       @ [ Border_top_width 2.
         ; Border_bottom_width 0.
         ; Border_left_width 0.
         ; Border_right_width 0.
         ; Border_color (Dock_style.opacity Dock_style.repl 0.)
         ; Radius 0.
         ])
    |> fun base ->
    Style.with_state_exn
      base
      Selected
      [ Dock_style.fill Dock_style.body
      ; Border_color Dock_style.repl
      ; Foreground (Theme.color Primary)
      ]
    |> fun selected ->
    Style.with_state_exn selected Hovered [ Dock_style.fill (Color.rgb_exn 0x262a35) ]
    |> fun hovered ->
    Style.with_state_exn hovered Pressed [ Dock_style.fill (Color.rgb_exn 0x303644) ]
    |> fun pressed ->
    Style.with_state_exn pressed Focused [ Dock_style.fill (Color.rgb_exn 0x233239) ]
  in
  let appearance =
    Tab_bar.Appearance.create
      ~variant:Underline
      ~height:40.
      ~gap:1.
      ~padding:12.
      ~tab_style
      ()
    |> ok
  in
  let content =
    if show_tab
    then (
      let label =
        View.row
          ~style:(style [ Align_items Center; Gap (px 7.) ])
          [ Resources.icon resources Terminal ~size:14. ~color:Dock_style.repl ()
          ; Theme.text ~size:12. ~tone:Primary "ChatML REPL"
          ]
      in
      [ ( repl
        , View.Tab_content.create
            ~label:(Custom label)
            ~suffix:
              (View.button
                 ~style:(Theme.button_style ~kind:Quiet ~compact:false)
                 ~accessible_name:"Close REPL tab"
                 ~on_click:(fun () -> dispatch t Close_tab)
                 "×")
            ()
          |> ok )
      ])
    else []
  in
  View.tab_bar_with_content
    ~key:(Key.of_string_exn "studio-repl-file-tabs")
    ~config
    ~appearance
    ~content
    ~on_select:(fun id ->
      if Choice.Id.equal repl id
      then dispatch t (Move Editor_tab)
      else if show_repl
      then dispatch t (Move Hidden)
      else Effect.Ignore)
    ()
  |> ok
;;

let render_console
      ?capture
      ?setup
      ?(trace = fun _ -> None)
      t
      ~width
      ~window_height
      ~resources
      ~host_name
  =
  let service, snapshot = snapshot t.owner.access t.owner.offline in
  let retained =
    Option.is_some service && Option.equal phys_equal service t.local.service
  in
  let details =
    match if retained then t.local.assistance else None_open with
    | None_open -> Repl_view.No_details
    | Type text -> Inspected text
    | Suggestions (_, names) -> Completions names
  in
  let service_allows f = Option.exists service ~f in
  Repl_view.render
    ~placement:t.local.placement
    ~focus_header:(Option.some_if t.local.focus_header t.local.focus_serial)
    ~width
    ~short_window:(Dock.short_window ~window_height)
    ~resources
    ~snapshot
    ~capture:
      (Option.first_some capture (Option.map t.selected ~f:Service.Selection.capture))
    ~setup
    ~host_name
    ~create_available:(Option.is_some t.selected && service_allows Service.can_create)
    ~authorized:(service_allows Service.authorized)
    ~close_supported:(service_allows Service.close_supported)
    ~retry_available:(service_allows Service.can_retry)
    ~working:t.local.working
    ~has_draft:t.local.has_draft
    ~notice:(if retained then t.local.notice else None)
    ~details
    ~viewport:(if retained then t.local.viewport else None)
    ~has_reading_anchor:(retained && Option.is_some t.local.reading_anchor)
    ~scroll:(if retained then t.local.scroll else None)
    ~input:
      (Option.some_if
         (t.local.retain_composer || Option.is_some (Service.Snapshot.instance snapshot))
         (fun style ->
            let generation = t.local.draft_generation in
            Input.view ~style ~on_event:(on_editor t.owner ~generation) t.input
            |> fun input ->
            View.with_key input (Key.of_string_exn (sprintf "repl-draft-%d" generation))))
    ~on_action:(dispatch t)
    ~trace
;;

let render t ~layout ~resources ~host_name ~source_label ~source ?explorer ?inspector () =
  let width = Layout.width layout in
  let window_height = Layout.height layout in
  let compact = Layout.compact layout in
  let expanded = expanded t in
  let active_dock = Repl_placement.equal t.local.placement Docked in
  let pure_properties =
    match t.local.placement with
    | Hidden | Docked -> []
    | Editor_tab | Expanded _ -> [ Style.Property.Display Hidden ]
  in
  let px = Length.px_exn
  and style = Style.create_exn
  and key = Key.of_string_exn in
  let source =
    View.column
      ~key:(key "studio-repl-source")
      ~style:
        (style (pure_properties @ [ Grow 1.; Min_height (px 0.); Min_width (px 0.) ]))
      [ source ]
  in
  let height = Dock.height ~selected:Repl ~width ~window_height in
  let dock =
    if expanded
    then []
    else
      [ Dock.header
          ~selected:Repl
          ~expanded:active_dock
          ~width
          ~available:(Dock.Panel.equal Repl)
          ~resources
          ~on_select:(fun _ -> dispatch t (Move Docked))
          ~on_toggle:(fun () ->
            dispatch t (Move (if active_dock then Hidden else Docked)))
      ]
  in
  let left, right =
    if expanded
    then [], None
    else Option.to_list explorer, if compact then None else inspector
  in
  let console_slot =
    View.column
      ~key:(key "studio-repl-console-slot")
      ~style:
        (style
           (match t.local.placement with
            | Hidden -> [ Display Hidden ]
            | Docked -> [ Height (px (height -. 42.)); Shrink 0.; Min_width (px 0.) ]
            | Editor_tab | Expanded _ ->
              [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ]))
      [ render_console t ~width ~window_height ~resources ~host_name ]
  in
  let center =
    View.column
      ~key:(key "studio-repl-center")
      ~style:(style [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ])
      ([ tabs t ~source_label ~resources; source ]
       @ (if active_dock then dock else [])
       @ [ console_slot ]
       @ if active_dock then [] else dock)
  in
  { Ochat_desktop_ui.Workbench.title = "Agent Studio"
  ; body =
      View.column
        ~key:(key "studio-repl-workspace")
        ~style:(style [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ])
        [ View.row
            ~key:(key "studio-repl-title")
            ~style:
              (style
                 [ Padding_left (px 20.)
                 ; Padding_right (px 20.)
                 ; Align_items Center
                 ; Gap (px 10.)
                 ; Height (px 68.)
                 ; Shrink 0.
                 ; Border_bottom_width 1.
                 ; Border_color Theme.line
                 ])
            [ View.row
                ~style:
                  (style
                     [ Padding (px 7.)
                     ; Radius 7.
                     ; Dock_style.fill (Color.rgb_exn 0x282638)
                     ])
                [ Resources.icon resources Terminal ~size:18. ~color:Dock_style.traces ()
                ]
            ; View.column
                ~style:(style [ Gap (px 1.); Grow 1. ])
                [ Theme.text ~size:19. ~weight:650 "Studio"
                ; Theme.text ~size:12. ~tone:Secondary ("OChat / " ^ source_label)
                ]
            ]
        ; View.row
            ~key:(key "studio-repl-layout")
            ~style:(style [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ])
            (left @ [ center ])
        ]
  ; inspector = right
  ; developer_dock = None
  }
;;
