open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
module Studio = Desktop_studio
module Copy = Studio.Remote_copy
module Path = Source.Portable_path
module Name = Studio.Documents.Files.Copy_name
module Cont = Bonsai.Cont
module Var = Cont.Expert.Var
module Effect = Bonsai.Effect
module Input = Gpuio_eio.Text_input
module Theme = Desktop_theme

type source =
  | Local_folder
  | Retained of int
  | Remote
[@@deriving equal]

type review =
  | Loading
  | Ready of Copy.t * Path.t
  | Unavailable of string

type form =
  { id : int
  ; visit : int
  ; mutable selection : int
  ; mutable source : source
  ; mutable review : review option
  ; mutable name : string
  ; mutable busy : bool
  ; mutable error : string option
  }

type t =
  { open_ : unit -> Workbench.action
  ; sheet :
      resources:Resources.registered -> compact:bool -> Workbench.action View.t option
  }

let px = Length.px_exn
let css = Style.create_exn
let default_name = "Working copy"

let is_open studio forms form =
  Int.equal (Studio.visit_generation studio) form.visit
  && Option.exists (Var.get forms) ~f:(phys_equal form)
;;

let update studio forms form f =
  Effect.of_thunk (fun () ->
    if is_open studio forms form && not form.busy
    then (
      f ();
      Var.set forms (Some form)))
;;

let clear studio forms form () =
  Effect.of_thunk (fun () -> if is_open studio forms form then Var.set forms None)
;;

let choose studio forms form source =
  let open Effect.Let_syntax in
  let%bind invoke =
    Effect.of_thunk (fun () ->
      if (not (is_open studio forms form)) || form.busy
      then None
      else (
        form.selection <- form.selection + 1;
        form.source <- source;
        form.error <- None;
        form.review
        <- (match source with
            | Remote -> Some Loading
            | Local_folder | Retained _ -> None);
        Var.set forms (Some form);
        Option.some_if (equal_source source Remote) form.selection))
  in
  match invoke with
  | None -> Effect.Ignore
  | Some selected ->
    let visible () = is_open studio forms form && Int.equal selected form.selection in
    Studio.review_copy studio ~visible ~on_result:(fun result ->
      update studio forms form (fun () ->
        if visible ()
        then (
          let reviewed =
            match result with
            | Ok copy ->
              let name = Copy.project_name copy ^ " copy" in
              if String.equal form.name default_name && Result.is_ok (Name.create name)
              then form.name <- name;
              Ready (copy, Copy.entry copy)
            | Error { Agent_protocol.Error.code = Permission_denied | Unauthenticated; _ }
              -> Unavailable "This account cannot read the selected Project capture."
            | Error { code = Invalid_request | Resource_limit; message; _ } ->
              Unavailable message
            | Error _ ->
              Unavailable "Select a current authorized Project capture and try again."
          in
          form.review <- Some reviewed)))
;;

let launch studio ~window forms form name =
  let open Effect.Let_syntax in
  let%bind start =
    Effect.of_thunk (fun () ->
      if (not (is_open studio forms form)) || form.busy
      then None
      else (
        match form.source, form.review with
        | Remote, Some (Ready (copy, initial)) when Copy.current copy ->
          (match Name.create name with
           | Error error ->
             form.error <- Some (Error.to_string_hum error);
             Var.set forms (Some form);
             None
           | Ok name ->
             form.busy <- true;
             form.error <- None;
             Var.set forms (Some form);
             Some (`Copy (copy, initial, name)))
        | Remote, _ -> None
        | Local_folder, _ ->
          Var.set forms None;
          Some `Local
        | Retained copy, _ ->
          Var.set forms None;
          Some (`Retained copy)))
  in
  match start with
  | None -> Effect.Ignore
  | Some `Local -> Studio.pick_local studio window
  | Some (`Retained id) -> Studio.select_local studio id
  | Some (`Copy (copy, initial, name)) ->
    let config =
      File_dialog.Open.create
        ~selection:Directories
        ~title:"Choose a parent folder for the local working copy"
        ~accept_label:"Choose folder"
        ()
      |> Or_error.ok_exn
    in
    let visible () = is_open studio forms form in
    let failed error =
      if visible ()
      then (
        form.busy <- false;
        form.error <- error;
        Var.set forms (Some form))
    in
    let%bind answer = Gpuio_eio.File_dialog.open_ window ~config in
    (match answer with
     | Ok (Some [ path ]) ->
       Studio.install_copy
         studio
         copy
         path
         ~name
         ~initial
         ~visible
         ~on_committed:(fun () -> if visible () then Var.set forms None)
         ~on_error:(fun error -> failed (Some error))
     | Ok None | Error Closed -> Effect.of_thunk (fun () -> failed None)
     | Ok (Some _) | Error _ ->
       Effect.of_thunk (fun () ->
         failed (Some "The parent folder could not be selected.")))
;;

let field title body =
  View.column
    ~style:(css [ Gap (px 5.) ])
    [ Theme.text ~size:13. ~weight:600 title; body ]
;;

let render studio ~window forms resources form input ~compact =
  let current = Studio.view studio in
  let options =
    [ "Choose an existing folder on This Mac", Local_folder ]
    @ List.map current.local_copies ~f:(fun (name, id) -> name, Retained id)
    @
    if Studio.can_review_copy studio || equal_source form.source Remote
    then [ "Remote Project capture", Remote ]
    else []
  in
  let labels = List.map options ~f:snd in
  let source =
    Studio_widgets.choice
      ~label:"Working copy source"
      ~values:options
      ~selected:(Studio_widgets.selected_index labels (Some form.source) equal_source)
      ~changed:(choose studio forms form)
  in
  let message, fields =
    match form.source, form.review with
    | Local_folder, _ -> "Open an existing local folder. Save writes to that folder.", []
    | Retained _, _ ->
      "Reopen this retained local working copy and its existing tabs.", []
    | Remote, Some (Ready (copy, member)) when Copy.current copy ->
      ( "Create a separate working copy on This Mac from the verified "
        ^ Copy.host_name copy
        ^ " capture. Save writes only to the local copy."
      , [ field
            "Open member"
            (Studio_widgets.choice
               ~label:"Open member"
               ~values:
                 (List.map (Copy.members copy) ~f:(fun path -> Path.to_string path, path))
               ~selected:
                 (Studio_widgets.selected_index
                    (Copy.members copy)
                    (Some member)
                    Path.equal)
               ~changed:(fun member ->
                 update studio forms form (fun () ->
                   form.review <- Some (Ready (copy, member)))))
        ; field
            "Local folder name"
            (Input.view
               input
               ~initial_text:form.name
               ~style:(New_session.input_style ~compact)
               ~on_event:(function
               | Text_input.Event.Changed snapshot
                 when Option.is_none (Text_input.Snapshot.composition snapshot) ->
                 update studio forms form (fun () ->
                   form.name <- Text_input.Snapshot.text snapshot;
                   form.error <- None)
               | _ -> Effect.Ignore))
        ; Theme.text
            ~tone:Muted
            ~size:12.
            "Unsaved edits stay in their current working copy."
        ] )
    | Remote, Some (Ready _) ->
      ( "The original runtime approval or Project capture changed. Choose an authorized \
         source."
      , [] )
    | Remote, Some Loading -> "Verifying the selected remote capture…", []
    | Remote, Some (Unavailable reason) -> reason, []
    | Remote, None ->
      "Open an authorized named runtime Project capture before creating a copy.", []
  in
  let note =
    if Studio.can_review_copy studio || equal_source form.source Remote
    then None
    else
      Some "Open an authorized named runtime Project capture to create a new local copy."
  in
  let body =
    View.column
      ~style:(css [ Gap (px 9.) ])
      ([ Theme.text
           ~size:13.
           ~tone:Muted
           "Choose a Project source and the first file to open."
       ; field "Source" source
       ; Theme.text ~size:12. ~tone:Muted message
       ]
       @ fields
       @ Option.to_list (Option.map note ~f:(Theme.text ~tone:Muted ~size:12.))
       @ Option.to_list (Option.map form.error ~f:(Theme.text ~tone:Attention ~size:12.))
      )
  in
  let confirm_label, enabled =
    match form.source, form.review with
    | Local_folder, _ -> "Choose folder", true
    | Retained _, _ -> "Open", true
    | Remote, Some (Ready (copy, _)) ->
      ( "Create local copy and open"
      , Copy.current copy && Result.is_ok (Name.create form.name) )
    | Remote, _ -> "Create local copy and open", false
  in
  Confirmation_sheet.create_with_content
    ~key:(Key.of_int form.id)
    ~title:"Open working copy"
    ~focus_cancel:true
    ~close:(resources, "Close Open working copy")
    ~leading:(Studio_widgets.sheet_glyph ~form:true resources Workspace)
    ~width:468.
    ~body_max_height:(if compact then 335. else 430.)
    ~content:body
    ~cancel:(clear studio forms form)
    ~confirm_label
    ~confirm:(fun () ->
      match form.source with
      | Remote -> Effect.map (Input.submit input) ~f:ignore
      | Local_folder | Retained _ -> launch studio ~window forms form form.name)
    ~confirm_enabled:(enabled && not form.busy)
    ~destructive:false
    ~compact
    ()
;;

let component studio ~window graph =
  let open Cont.Let_syntax in
  let forms = Var.create None in
  let serial = ref 0 in
  let form =
    let%arr form = Var.value forms
    and _changed = Studio.changes studio in
    Option.filter form ~f:(is_open studio forms)
  in
  let inputs =
    let selected =
      let%arr form = form in
      Option.value_map form ~default:Int.Map.empty ~f:(fun form ->
        Int.Map.singleton form.id form)
    in
    Cont.assoc
      (module Int)
      selected
      ~f:(fun _ form graph ->
        let config =
          Text_input.Config.create
            ~mode:Single_line
            ~label:"Local folder name"
            ~submit_on_enter:true
            ()
          |> Or_error.ok_exn
        in
        let on_submit =
          let%arr form = form in
          fun submission ->
            launch studio ~window forms form (Text_input.Submission.text submission)
        in
        Input.create window ~config:(Cont.return config) ~on_submit graph)
      graph
  in
  let%arr form = form
  and inputs = inputs
  and _current = Studio.changes studio in
  { open_ =
      (fun () ->
        Effect.of_thunk (fun () ->
          let current = Studio.view studio in
          let source =
            Option.value_map current.local ~default:Local_folder ~f:(fun (_, id) ->
              Retained id)
          in
          Int.incr serial;
          Var.set
            forms
            (Some
               { id = !serial
               ; visit = Studio.visit_generation studio
               ; selection = 0
               ; source
               ; review = None
               ; name = default_name
               ; busy = false
               ; error = None
               })))
  ; sheet =
      (fun ~resources ~compact ->
        Option.bind form ~f:(fun form ->
          Option.map (Map.find inputs form.id) ~f:(fun input ->
            render studio ~window forms resources form input ~compact)))
  }
;;
