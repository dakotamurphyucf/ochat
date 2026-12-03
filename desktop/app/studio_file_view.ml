open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Studio = Desktop_studio
module Docs = Studio.Documents
module Tab = Docs.Tab
module Edits = Studio_file_edit
module Review = Edits.Review
module Files = Docs.Files
module Input = Gpuio_eio.Text_input
module Scope = Gpuio_eio.Scope
module Var = Bonsai.Cont.Expert.Var
module Effect = Bonsai.Effect
module Cont = Bonsai.Cont
module Theme = Desktop_theme

type action = Workbench.action

type t =
  { controls : unit -> action View.t * action Command.Registry.t
  ; sheet : compact:bool -> action View.t option
  }

type operation =
  | Create of int
  | Rename of Tab.t * Files.Observation.t

type form =
  { id : int
  ; operation : operation
  ; initial : string
  ; mutable text : string
  ; mutable busy : bool
  ; mutable issue : string option
  }

let px = Length.px_exn
let css = Style.create_exn
let key = Key.of_string_exn

let name form =
  match form.operation with
  | Rename _ when String.equal form.initial form.text ->
    Or_error.error_string "Enter a different file name."
  | Create _ | Rename _ -> Files.Name.create form.text
;;

let mounted studio (form : form) =
  match form.operation with
  | Create id ->
    Option.exists (Studio.view studio).local ~f:(fun (_, copy) -> Int.equal copy id)
  | Rename (tab, expected) ->
    Studio.can_rename studio
    && Option.exists (Docs.current (Studio.documents studio)) ~f:(phys_equal tab)
    && Option.exists (Tab.local tab) ~f:(phys_equal expected)
;;

let active forms form = Option.exists (Var.get forms) ~f:(phys_equal form)

let submit studio forms form text =
  let open Effect.Let_syntax in
  let%bind request =
    Effect.of_thunk (fun () ->
      if form.busy || not (active forms form && mounted studio form)
      then None
      else (
        form.text <- text;
        match name form with
        | Error error ->
          form.issue <- Some (Error.to_string_hum error);
          Var.set forms (Some form);
          None
        | Ok name ->
          form.busy <- true;
          form.issue <- None;
          Var.set forms (Some form);
          Some name))
  in
  match request with
  | None -> Effect.Ignore
  | Some name ->
    let on_result result =
      Effect.of_thunk (fun () ->
        if active forms form
        then (
          match result with
          | Ok () -> Var.set forms None
          | Error message ->
            form.issue <- Some message;
            form.busy <- false;
            Var.set forms (Some form)))
    in
    (match form.operation with
     | Create copy -> Studio.create_chatmd studio ~copy name ~on_result
     | Rename (tab, _) -> Studio.rename_chatmd studio ~tab name ~on_result)
;;

let render_form studio forms form editor ~compact =
  let title, confirm_label =
    match form.operation with
    | Create _ -> "New ChatMD file", "Create and open"
    | Rename _ -> "Rename ChatMD file", "Rename"
  in
  let issue =
    Option.first_some
      form.issue
      (Result.error (name form) |> Option.map ~f:Error.to_string_hum)
  in
  let content =
    View.column
      ~style:(css [ Gap (px 8.) ])
      ([ Theme.text ~size:13. ~weight:600 "File name"
       ; Input.view
           editor
           ~initial_text:form.initial
           ~style:(New_session.input_style ~compact)
           ~on_event:(function
           | Text_input.Event.Changed snapshot
             when active forms form
                  && (not form.busy)
                  && Option.is_none (Text_input.Snapshot.composition snapshot) ->
             Effect.of_thunk (fun () ->
               if active forms form
               then (
                 form.text <- Text_input.Snapshot.text snapshot;
                 form.issue <- None;
                 Var.set forms (Some form)))
           | _ -> Effect.Ignore)
       ]
       @ Option.to_list (Option.map issue ~f:(Theme.text ~tone:Attention ~size:12.)))
  in
  Confirmation_sheet.create_with_content
    ~key:(Key.of_int form.id)
    ~title
    ~standard:true
    ~width:468.
    ?subtitle:
      (Option.map (Studio.view studio).local ~f:(fun (name, _) ->
         "Working-copy folder “" ^ name ^ "”"))
    ~body_max_height:(if compact then 235. else 320.)
    ~content
    ~cancel:(fun () ->
      Effect.of_thunk (fun () ->
        if active forms form && not form.busy then Var.set forms None))
    ~confirm_label
    ~confirm:(fun () -> Effect.map (Input.submit editor) ~f:ignore)
    ~confirm_enabled:((not form.busy) && Result.is_ok (name form))
    ~destructive:false
    ~compact
    ()
;;

let excerpt text ~line =
  let valid_prefix line =
    let rec take size =
      let prefix = String.prefix line size in
      if String.Utf8.is_valid prefix then prefix else take (size - 1)
    in
    if String.length line <= 384 then line else take 384 ^ "…"
  in
  List.drop (String.split_lines text) (Int.max 0 (line - 1))
  |> Fn.flip List.take 8
  |> List.map ~f:valid_prefix
  |> String.concat ~sep:"\n"
;;

let changed_line before after =
  let rec first index before after =
    match before, after with
    | a :: before, b :: after when String.equal a b -> first (index + 1) before after
    | [], [] -> 0
    | _ -> index
  in
  first 0 (String.split_lines before) (String.split_lines after)
;;

let comparison edit review ~compact =
  let draft = Review.draft review in
  let disk = Review.on_disk review in
  let line = changed_line draft disk in
  let example label bytes =
    View.column
      ~style:
        (css
           [ Grow 1.
           ; Min_width (px 0.)
           ; Border_width 1.
           ; Border_color Theme.line
           ; Radius 5.
           ])
      [ View.row
          ~style:(css [ Padding (px 6.) ])
          [ Theme.text ~tone:Secondary ~size:11. label ]
      ; View.column
          ~style:
            (css
               [ Height (px 77.)
               ; Padding (px 7.)
               ; Overflow_y Scroll
               ; Background (Background.solid Studio_widgets.base)
               ])
          [ Theme.mono ~size:10.5 ~tone:Secondary (excerpt bytes ~line) ]
      ]
  in
  let dirty = Review.dirty review in
  let title = if Review.conflict review then "File changed on disk" else "Reload file?" in
  let consequences =
    Option.value
      (Review.notice review)
      ~default:(Review.member review ^ " will load the version shown from disk.")
  in
  Confirmation_sheet.create_with_content
    ~key:(key "studio-file-comparison")
    ~title
    ~width:416.
    ~subtitle:consequences
    ~body_max_height:(if compact then 262. else 320.)
    ~content:
      ((if compact then View.column else View.row)
         ~style:(css [ Gap (px 7.) ])
         [ example (if dirty then "Your draft" else "Current editor") draft
         ; example "On disk" disk
         ])
    ~cancel_label:"Keep editing"
    ~promote_cancel:true
    ~cancel:(fun () -> Edits.dismiss edit review)
    ~confirm_label:(if dirty then "Back up and reload" else "Reload file")
    ~confirm:(fun () -> Edits.reload edit review)
    ~confirm_enabled:true
    ~destructive:dirty
    ~compact
    ()
;;

let menu_style =
  css
    [ Min_height (px 34.)
    ; Padding_left (px 8.)
    ; Padding_right (px 8.)
    ; Border_width 1.
    ; Radius 6.
    ; Border_color Theme.line
    ; Background (Background.solid Theme.raised)
    ]
  |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
;;

let controls studio forms serial ~open_copy =
  let docs = Studio.documents studio in
  let edit = Studio.file_edits studio in
  let doc = Docs.current docs in
  let target = Studio.file_target studio in
  let projection = Studio.view studio in
  let enabled =
    not
      (projection.busy
       || Docs.busy docs
       || Option.exists (Var.get forms) ~f:(mounted studio)
       || Option.is_some (Edits.review edit)
       || Option.is_some (Docs.pending_close docs))
  in
  let open_form operation initial =
    Effect.of_thunk (fun () ->
      if not (Option.exists (Var.get forms) ~f:(mounted studio))
      then (
        Int.incr serial;
        let form =
          { id = !serial; operation; initial; text = initial; busy = false; issue = None }
        in
        if mounted studio form then Var.set forms (Some form)))
  in
  let with_target action () =
    Option.value_map target ~default:Effect.Ignore ~f:(action edit)
  in
  let shortcut key =
    Some
      (Shortcut.create ~key ~modifiers:[ Primary ] ~priority:Override ()
       |> Or_error.ok_exn)
  in
  let action name label allowed key on_invoke =
    let id = Command.Id.of_string ("ochat.studio.file." ^ name) |> Or_error.ok_exn in
    let cmd =
      Command.create
        ~id
        ~label
        ~enabled:(enabled && allowed)
        ~shortcuts:(Option.to_list key)
        ~on_invoke
        ()
      |> Or_error.ok_exn
    in
    Menu.Item.Command id, cmd
  in
  let actions =
    [ action "open" "Open working copy…" true None open_copy
    ; action "new" "New ChatMD file…" (Option.is_some projection.local) None (fun () ->
        Option.value_map projection.local ~default:Effect.Ignore ~f:(fun (_, id) ->
          open_form (Create id) "Untitled.chatmd"))
    ; action "rename" "Rename…" (Studio.can_rename studio) None (fun () ->
        Option.bind doc ~f:(fun tab ->
          Option.map (Tab.local tab) ~f:(fun observed -> tab, observed))
        |> Option.value_map ~default:Effect.Ignore ~f:(fun (tab, observed) ->
          open_form (Rename (tab, observed)) (Tab.label tab)))
    ; action "save" "Save" (Option.is_some target) (shortcut "s") (with_target Edits.save)
    ; action
        "reload"
        "Reload from disk…"
        (Option.is_some target)
        None
        (with_target Edits.compare_disk)
    ; action
        "restore"
        "Restore backed-up draft"
        (Option.exists target ~f:(Edits.has_backup edit))
        None
        (with_target Edits.restore)
    ; action "capture" "Capture saved sources" (Studio.can_capture studio) None (fun () ->
        Studio.capture_saved studio)
    ; action "close" "Close source tab" (Option.is_some doc) (shortcut "w") (fun () ->
        Option.value_map doc ~default:Effect.Ignore ~f:(Docs.close docs))
    ]
  in
  let items, commands = List.unzip actions in
  let menu = Menu.create ~label:"File actions" items |> Or_error.ok_exn in
  ( View.menu_button ~key:(key "studio-file-actions") ~style:menu_style ~menu ()
  , Command.Registry.create commands |> Or_error.ok_exn )
;;

let await request =
  let promise, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await promise
;;

let select_basename window clock forms form input =
  Effect.of_thunk (fun () ->
    ignore
      (Scope.start
         (Gpuio_eio.App.Window.scope window)
         ~f:(fun () ->
           let rec mount remaining =
             if active forms form && remaining > 0
             then (
               match await (Input.read_snapshot input) with
               | Ok snapshot
                 when Text_input.Snapshot.focused snapshot
                      && String.equal form.initial (Text_input.Snapshot.text snapshot)
                      && Option.is_none (Text_input.Snapshot.composition snapshot) ->
                 let head = String.length form.initial - String.length ".chatmd" in
                 let selection =
                   Text_input.Selection.create ~anchor:0 ~head |> Or_error.ok_exn
                 in
                 ignore (await (Input.select input selection) : (_, _) Result.t)
               | Ok snapshot
                 when not (String.equal form.initial (Text_input.Snapshot.text snapshot))
                 -> ()
               | Ok _ | Error _ ->
                 Eio.Time.Mono.sleep clock 0.025;
                 mount (remaining - 1))
           in
           mount 30)
         ~on_result:(fun _ -> Effect.Ignore)
       : _ Or_error.t))
;;

let component studio ~window ~clock ~open_copy graph =
  let open Cont.Let_syntax in
  let forms = Var.create None in
  let serial = ref 0 in
  let current =
    let%arr candidate = Var.value forms
    and _studio = Studio.changes studio
    and _documents = Docs.changes (Studio.documents studio) in
    Option.filter candidate ~f:(mounted studio)
  in
  let editing =
    let%arr current = current in
    Option.value_map current ~default:Int.Map.empty ~f:(fun form ->
      Int.Map.singleton form.id form)
  in
  let inputs =
    Cont.assoc
      (module Int)
      editing
      ~f:(fun _ form graph ->
        let config =
          let%arr form = form in
          Text_input.Config.create
            ~mode:Single_line
            ~label:"File name"
            ~auto_focus:true
            ~submit_on_enter:true
            ~read_only:form.busy
            ()
          |> Or_error.ok_exn
        in
        let on_submit =
          let%arr form = form in
          fun submission ->
            submit studio forms form (Text_input.Submission.text submission)
        in
        Input.create window ~config ~on_submit graph)
      graph
  in
  let ready =
    let%arr current = current
    and inputs = inputs in
    Option.bind current ~f:(fun form -> Option.some_if (Map.mem inputs form.id) form.id)
  in
  let on_ready =
    let%arr current = current
    and inputs = inputs in
    function
    | Some id ->
      (match current, Map.find inputs id with
       | Some form, Some input when Int.equal form.id id ->
         select_basename window clock forms form input
       | _ -> Effect.Ignore)
    | None -> Effect.Ignore
  in
  Cont.Edge.on_change ready ~equal:[%equal: int option] ~callback:on_ready graph;
  let%arr current = current
  and inputs = inputs
  and _studio = Studio.changes studio
  and _documents = Docs.changes (Studio.documents studio) in
  { controls = (fun () -> controls studio forms serial ~open_copy)
  ; sheet =
      (fun ~compact ->
        match current with
        | Some form ->
          Option.map (Map.find inputs form.id) ~f:(fun input ->
            render_form studio forms form input ~compact)
        | None ->
          let edit = Studio.file_edits studio in
          Option.map (Edits.review edit) ~f:(fun review ->
            comparison edit review ~compact))
  }
;;
