open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Effect = Bonsai.Effect
module Controller = Desktop_session.Controller
module Profile = Ochat_desktop_hosts.Runtime_profile
module Id = Unique_id.Int ()

type named_catalog =
  { profile : Profile.t
  ; still_selected : unit -> bool
  }

type submission = unit ref

type review =
  { submission : submission
  ; catalog : (Library_chooser.t * Library_chooser.review) option
  }

type t =
  { id : Id.t
  ; intent : New_session.intent
  ; navigate : Workbench.Route.t -> Workbench.action
  ; runtimes : Desktop_creation_hosts.t option
  ; mutable submission : submission
  ; mutable workspace : string option
  ; mutable agent : string option
  ; mutable error : string option
  ; mutable busy : bool
  ; mutable creation_finished : bool
  ; mutable chooser : Library_chooser.t option
  ; mutable named_catalog : named_catalog option
  }

let create ~intent ~navigate ~runtimes =
  { id = Id.create ()
  ; intent
  ; navigate
  ; runtimes
  ; submission = ref ()
  ; workspace = None
  ; agent = None
  ; error = None
  ; busy = false
  ; creation_finished = false
  ; chooser = None
  ; named_catalog = None
  }
;;

let id t = t.id
let intent t = t.intent
let busy t = t.busy || t.creation_finished
let set_busy t busy = t.busy <- busy
let set_error t message = t.error <- Some message

let finish_creation t =
  t.creation_finished <- true;
  t.submission <- ref ();
  let runtime =
    Option.value_map t.named_catalog ~default:"" ~f:(fun named ->
      " on " ^ Profile.name named.profile)
  in
  set_error
    t
    ("The session"
     ^ runtime
     ^ " was created, but changed before opening. Select the current session in Sessions."
    )
;;

let navigate t = t.navigate
let catalog t = t.chooser
let runtimes t = t.runtimes
let submission t = t.submission
let current_submission t submission = phys_equal submission t.submission
let reviewed_catalog review = review.catalog

let review t =
  { submission = t.submission
  ; catalog =
      Option.map t.chooser ~f:(fun chooser -> chooser, Library_chooser.review chooser)
  }
;;

let current_review t (reviewed : review) =
  current_submission t reviewed.submission
  && Option.equal
       (fun (chooser, choices) (previous, expected) ->
          phys_equal chooser previous && Library_chooser.equal_review choices expected)
       (review t).catalog
       reviewed.catalog
;;

let use_named_receipt t named = t.named_catalog <- Some named

let selection_available t =
  (not t.creation_finished)
  &&
  match t.chooser with
  | Some chooser -> Library_chooser.is_current chooser
  | None ->
    Option.for_all t.named_catalog ~f:(fun named -> named.still_selected ())
    && Option.is_none t.runtimes
;;

let named_catalog t = t.named_catalog

let change_catalog t =
  let submission = ref () in
  t.submission <- submission;
  if not t.creation_finished then t.error <- None;
  t.chooser <- None;
  t.named_catalog <- None;
  submission
;;

let use_catalog t ?named chooser =
  t.chooser <- Some chooser;
  t.named_catalog <- named
;;

let source t ~env =
  Option.map2 t.workspace t.agent ~f:(fun workspace prompt_file ->
    Local_host.Source.create ~env ~workspace ~prompt_file)
;;

let fields form ~selected ~selecting ~checking_creation =
  let named = form.named_catalog in
  let receipt_only = Option.is_some named && Option.is_none form.chooser in
  let available = selection_available form && ((not receipt_only) || checking_creation) in
  let runtime_notice = Option.bind form.runtimes ~f:Desktop_creation_hosts.notice in
  let selected = if Option.is_none named then selected else None in
  let runtime =
    match named with
    | None -> New_session.This_mac
    | Some { profile; _ } -> Named (Profile.name profile)
  in
  let chosen get field = Option.first_some (Option.map selected ~f:get) field in
  let legacy =
    Option.map selected ~f:(fun source ->
      { Library_browser.workspace_name = Local_host.Source.workspace_name source
      ; agent_name = Local_host.Source.agent_name source
      })
  in
  let workspace_name, agent_name, agent_detail =
    match available || form.creation_finished, form.chooser with
    | false, _ -> None, None, None
    | true, None ->
      let agent =
        chosen Local_host.Source.agent_name (Option.map form.agent ~f:Filename.basename)
      in
      ( chosen
          Local_host.Source.workspace_name
          (Option.map form.workspace ~f:Filename.basename)
      , agent
      , agent )
    | true, Some chooser ->
      let workspace =
        Option.bind
          (Library_chooser.workspaces chooser).selected
          ~f:Library_service.Offered.row
      in
      let agent =
        Option.bind
          (Library_chooser.agents chooser).selected
          ~f:Library_service.Offered.row
      in
      ( Option.map workspace ~f:(Library_labels.workspace_name ~legacy)
      , Option.map agent ~f:(Library_labels.agent_name ~legacy)
      , Option.bind agent ~f:(fun row ->
          Option.map row.P.Prompt.current_revision ~f:Library_labels.revision) )
  in
  { New_session.intent = form.intent
  ; runtime
  ; workspace_name
  ; agent_name
  ; agent_detail
  ; legacy
  ; locked = Option.is_some selected && Option.is_none form.chooser
  ; busy = busy form || selecting
  ; checking_creation = checking_creation && available
  ; selection_available = available
  ; receipt_only
  ; error =
      (if form.creation_finished
       then form.error
       else
         List.find_map
           [ runtime_notice
           ; Option.some_if
               (receipt_only && not available)
               "The original creation receipt is no longer available on this approval."
           ; Option.bind form.chooser ~f:Library_chooser.workspace_notice
           ; form.error
           ; Option.some_if
               (Option.exists form.chooser ~f:Library_chooser.no_ready_agent)
               "No ready agent definition is available for this workspace."
           ]
           ~f:Fn.id)
  }
;;

let pick form window ~can_apply ~changed ~selection ~title ~accept set =
  let config =
    Gpuio.File_dialog.Open.create ~selection ~title ~accept_label:accept ()
    |> Or_error.ok_exn
  in
  let open Effect.Let_syntax in
  let%map result = Gpuio_eio.File_dialog.open_ window ~config in
  if can_apply () && not (busy form)
  then (
    (match result with
     | Ok (Some [ path ]) ->
       set (Gpuio.File_path.to_string path);
       form.error <- None
     | Ok None | Error Closed -> ()
     | Ok (Some _) | Error _ ->
       form.error <- Some "The native picker could not open this location.");
    changed ())
;;

let pick_workspace form window ~can_apply ~changed =
  pick
    form
    window
    ~can_apply
    ~changed
    ~selection:Directories
    ~title:"Choose a local workspace"
    ~accept:"Choose workspace"
    (fun path -> form.workspace <- Some path)
;;

let pick_definition form window ~can_apply ~changed =
  pick
    form
    window
    ~can_apply
    ~changed
    ~selection:Files
    ~title:"Choose a ChatMD agent definition"
    ~accept:"Choose definition"
    (fun path -> form.agent <- Some path)
;;

module Creation = struct
  type t =
    { session : Desktop_session.t
    ; pending : Controller.Pending.t
    ; agent : string
    ; workspace : string
    }

  type selection =
    | Selected of Desktop_session.t * P.Session_ref.t
    | Pending of Desktop_session.t * Controller.Pending.t

  type recovered =
    { session : Desktop_session.t
    ; reference : P.Session_ref.t
    ; agent : string
    ; workspace : string
    }

  type receipt =
    | Created of recovered
    | Failed of P.Error.t
    | Unknown of P.Error.t

  let original session pending ~agent ~workspace = { session; pending; agent; workspace }
  let lifecycle_error message = P.Error.create Internal_error ~message ~retryable:true ()

  let rec await_selection local =
    let binding = Desktop_session.binding local in
    let closed () =
      Error (lifecycle_error "The session view closed during attachment.")
    in
    match Controller.Binding.read binding with
    | None -> closed ()
    | Some state ->
      (match Controller.State.view state with
       | Opening ->
         (match
            Controller.Binding.await_after binding (Controller.State.revision state)
          with
          | None -> closed ()
          | Some _ -> await_selection local)
       | Failed error | Access_fenced error ->
         (match Controller.State.session state, Controller.State.pending state with
          | None, [ pending ] -> Ok (Pending (local, pending))
          | _ -> Error error)
       | Ready _ | Unattached _ | Created_unattached _ | Recovering _ | Detached ->
         Result.of_option
           (Option.map (Controller.State.session state) ~f:(fun reference ->
              Selected (local, reference)))
           ~error:(lifecycle_error "The host did not return a session identity."))
  ;;

  let select runtime ~clock ~selection ~mode ?can_dispatch () =
    let open Result.Let_syntax in
    let%bind local =
      Desktop_session.open_ runtime ~clock ~selection ~mode ?can_dispatch ()
    in
    match await_selection local with
    | Ok _ as result -> result
    | Error _ as result ->
      Desktop_session.close local;
      result
  ;;

  let check (t : t) =
    let always () = true in
    let binding = Desktop_session.binding t.session in
    let controller = Desktop_session.controller t.session in
    match Controller.reconcile controller ~binding t.pending with
    | Error error -> Unknown error, always
    | Ok request ->
      let still_current () = Controller.Request.is_current request ~for_binding:binding in
      (match Controller.Request.await request ~for_binding:binding with
       | Some (Ok (P.Command_receipt.Failed error)) ->
         Desktop_session.close t.session;
         Failed error, always
       | Some (Error error) -> Unknown error, still_current
       | Some (Ok (Committed (Created_session id))) ->
         let reference =
           Option.bind (Controller.Binding.read binding) ~f:Controller.State.session
         in
         (match reference with
          | Some reference when P.Id.Session.equal (P.Session_ref.session_id reference) id
            ->
            ( Created
                { session = t.session
                ; reference
                ; agent = t.agent
                ; workspace = t.workspace
                }
            , still_current )
          | _ ->
            ( Unknown (lifecycle_error "Could not match the original creation receipt.")
            , still_current ))
       | None | Some (Ok (Missing | Unavailable | Pending _ | Committed _)) ->
         ( Unknown
             (lifecycle_error
                "The original creation outcome is still unknown. Check again before \
                 retrying.")
         , always ))
  ;;
end
