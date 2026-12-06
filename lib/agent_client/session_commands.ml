open! Core
module P = Agent_protocol
include Session_command_catalog

module Section = struct
  module T = struct
    type t =
      | Details
      | Runs
      | Goals
      | Schedules
      | Skills
      | Recovery
    [@@deriving compare, equal, sexp]
  end

  include T
  include Comparable.Make (T)
end

module Source = struct
  type t =
    { revision : P.Id.Prompt_revision.t
    ; read : P.Authoring.Source_read.Host_read_request.t
    }
  [@@deriving sexp_of]

  let create ~revision read = { revision; read }

  let equal left right =
    P.Id.Prompt_revision.equal left.revision right.revision
    && P.Id.Authoring_root.equal left.read.root right.read.root
    && String.equal left.read.member right.read.member
  ;;
end

module Epoch = struct
  type t = unit ref

  let create () = ref ()
end

module Selection = struct
  type t =
    { session_ref : P.Session_ref.t
    ; session : P.Session.t
    ; attachment : P.Session.Attachment.t option
    ; sections : Section.Set.t
    ; source : Source.t option
    ; has_saved_user_history : bool
    ; provider_ready : bool
    ; admission_resolved : bool
    }
end

module Context = struct
  type t =
    { epoch : Epoch.t
    ; initialized_as : P.Initialize.Response.t option
    ; selection : Selection.t option
    }

  let create ~epoch ~initialized_as ~selection = { epoch; initialized_as; selection }
end

module Unavailable = struct
  type t =
    | Host_unavailable
    | Session_required
    | Selection_changed
    | Missing_scope of P.Scope.t
    | Section_unavailable
    | Attachment_required
    | Read_only
    | Session_not_idle
    | Session_not_ready_to_compact
    | Admission_unresolved
    | No_saved_user_history
    | Provider_unavailable
    | No_cancellable_operation
    | Source_unavailable
  [@@deriving equal, sexp_of]

  let message = function
    | Host_unavailable -> "Connect to a verified runtime host."
    | Session_required -> "Open a conversation first."
    | Selection_changed -> "The active session changed. Open it again."
    | Missing_scope scope -> "Requires " ^ P.Scope.to_string scope ^ " access."
    | Section_unavailable -> "This session section is unavailable."
    | Attachment_required -> "Attach to the selected session first."
    | Read_only -> "This session attachment is read-only."
    | Session_not_idle -> "The selected session must be running and idle."
    | Session_not_ready_to_compact ->
      "Compaction requires an idle or stopped session without an active operation."
    | Admission_unresolved -> "Resolve the earlier command outcome first."
    | No_saved_user_history -> "No saved user message was verified for this command."
    | Provider_unavailable -> "The selected provider is unavailable."
    | No_cancellable_operation -> "There is no cancellable foreground operation."
    | Source_unavailable -> "Pinned source is unavailable in Agent Studio."
  ;;
end

module Availability = struct
  type t =
    | Available
    | Unavailable of Unavailable.t
  [@@deriving equal, sexp_of]
end

module Row = struct
  type t =
    { metadata : Metadata.t
    ; availability : Availability.t
    }
end

module Input = struct
  type t =
    | Literal of string
    | Command of string
end

module Navigation = struct
  type t =
    | Sessions
    | Attention
    | New_session of P.Id.Server.t
    | Runtime_hosts
    | Organize of P.Id.Server.t
    | Studio
    | Testing
    | Repl
    | Work of P.Session_ref.t
    | Find of P.Session_ref.t * string option
    | Inspect of P.Session_ref.t * Section.t
    | Source of P.Session_ref.t * Source.t
  [@@deriving sexp_of]
end

module Target = Session_handle.Selected_control.Request

module Control = struct
  type t =
    { guard : Connection.Selection_guard.t
    ; attachment_id : P.Id.Attachment.t
    ; target : Target.t
    }

  module Outcome = Session_handle.Selected_control.Outcome

  let id t =
    match t.target with
    | Continue _ -> Id.Continue
    | Cancel _ -> Id.Cancel
    | Compact _ -> Id.Compact
  ;;

  let execute t handle =
    Session_handle.Selected_control.execute
      handle
      ~guard:t.guard
      ~attachment_id:t.attachment_id
      t.target
  ;;

  let execute_reconnecting t manager =
    Reconnect.execute_selected_control
      manager
      ~guard:t.guard
      ~attachment_id:t.attachment_id
      t.target
  ;;
end

module Action = struct
  type t =
    | Navigate of Navigation.t
    | Control of Control.t
end

let host (context : Context.t) scope =
  match context.initialized_as with
  | None -> Error Unavailable.Host_unavailable
  | Some initialization ->
    if P.Principal.has_scope initialization.principal scope
    then Ok initialization
    else Error (Unavailable.Missing_scope scope)
;;

let session (context : Context.t) =
  let open Result.Let_syntax in
  let%bind initialization = host context View_session_transcript in
  match context.selection with
  | None -> Error Unavailable.Session_required
  | Some selection ->
    let session_id = P.Session_ref.session_id selection.session_ref in
    if
      P.Id.Server.equal
        initialization.server_id
        (P.Session_ref.server_id selection.session_ref)
      && P.Id.Session.equal selection.session.id session_id
      && Option.for_all selection.attachment ~f:(fun attachment ->
        P.Id.Session.equal attachment.session_id session_id)
    then Ok selection
    else Error Unavailable.Selection_changed
;;

let writer (context : Context.t) =
  let open Result.Let_syntax in
  let%bind selection = session context in
  match selection.attachment with
  | None -> Error Unavailable.Attachment_required
  | Some { mode = Read_only; _ } -> Error Unavailable.Read_only
  | Some attachment ->
    let%map initialization = host context Send_messages in
    initialization, selection, attachment
;;

let resolved_admission (selection : Selection.t) =
  if selection.admission_resolved then Ok () else Error Unavailable.Admission_unresolved
;;

let idle (selection : Selection.t) =
  match selection.session.desired_state, selection.session.observed_state with
  | Running, Idle when Option.is_none selection.session.active_operation ->
    resolved_admission selection
  | _ -> Error Unavailable.Session_not_idle
;;

let compactable (selection : Selection.t) =
  match selection.session.observed_state with
  | (Idle | Stopped) when Option.is_none selection.session.active_operation ->
    resolved_admission selection
  | _ -> Error Unavailable.Session_not_ready_to_compact
;;

let cancellable (session : P.Session.t) =
  match session.active_operation with
  | Some { state = Starting | Running; generation; id; _ }
    when Int.equal generation session.generation -> Ok id
  | _ -> Error Unavailable.No_cancellable_operation
;;

type resolved =
  | Navigate of Navigation.t
  | Control of
      { initialized_as : P.Initialize.Response.t
      ; attachment_id : P.Id.Attachment.t
      ; target : Target.t
      }

let inspect context section =
  let open Result.Let_syntax in
  let%bind selection = session context in
  if Set.mem selection.sections section
  then Ok (Navigate (Inspect (selection.session_ref, section)))
  else Error Unavailable.Section_unavailable
;;

let control context target =
  let open Result.Let_syntax in
  let%bind initialization, selection, attachment = writer context in
  let%map target = target selection in
  Control { initialized_as = initialization; attachment_id = attachment.id; target }
;;

let resolve context id argument =
  let open Result.Let_syntax in
  match (id : Id.t) with
  | Sessions -> Ok (Navigate Sessions)
  | Attention -> Ok (Navigate Attention)
  | New_session ->
    let%map initialization = host context Create_sessions in
    Navigate (New_session initialization.server_id)
  | Runtime_hosts -> Ok (Navigate Runtime_hosts)
  | Organize ->
    let%map initialization = host context View_organization in
    Navigate (Organize initialization.server_id)
  | Studio -> Ok (Navigate Studio)
  | Testing -> Ok (Navigate Testing)
  | Repl -> Ok (Navigate Repl)
  | Work ->
    let%bind selection = session context in
    if Option.is_some selection.attachment
    then Ok (Navigate (Work selection.session_ref))
    else Error Unavailable.Attachment_required
  | Find ->
    let%map selection = session context in
    Navigate (Find (selection.session_ref, argument))
  | Details -> inspect context Details
  | Runs -> inspect context Runs
  | Goals -> inspect context Goals
  | Schedules -> inspect context Schedules
  | Skills -> inspect context Skills
  | Recovery -> inspect context Recovery
  | Source ->
    let%bind selection = session context in
    (match selection.source, selection.session.prompt_revision with
     | Some source, Some revision when P.Id.Prompt_revision.equal source.revision revision
       -> Ok (Navigate (Source (selection.session_ref, source)))
     | _ -> Error Unavailable.Source_unavailable)
  | Continue ->
    control context (fun selection ->
      let%bind () = idle selection in
      if not selection.has_saved_user_history
      then Error Unavailable.No_saved_user_history
      else if not selection.provider_ready
      then Error Unavailable.Provider_unavailable
      else
        Ok
          (Target.Continue
             { generation = selection.session.generation
             ; revision = selection.session.revision
             }))
  | Cancel ->
    control context (fun selection ->
      let%map operation = cancellable selection.session in
      Target.Cancel operation)
  | Compact ->
    control context (fun selection ->
      let%map () = compactable selection in
      Target.Compact { revision = selection.session.revision })
;;

let rows context ~surface ~matches =
  List.filter_map definitions ~f:(fun (metadata, surfaces) ->
    if on_surface surfaces surface && matches metadata
    then (
      let availability =
        match resolve context metadata.id None with
        | Ok _ -> Availability.Available
        | Error reason -> Availability.Unavailable reason
      in
      Some { Row.metadata; availability })
    else None)
;;

let help context ~surface = rows context ~surface ~matches:(fun _ -> true)

let complete context ~surface ~query =
  if not (valid_line query)
  then []
  else (
    let matches =
      match surface with
      | Surface.Launcher ->
        let query = String.lowercase (String.strip query) in
        fun metadata ->
          List.exists
            (metadata.Metadata.title :: metadata.help :: names metadata)
            ~f:(fun text -> String.is_substring (String.lowercase text) ~substring:query)
      | Composer | Terminal ->
        let word, _ = word_and_argument surface query in
        fun metadata ->
          List.exists (names metadata) ~f:(fun name -> String.is_prefix name ~prefix:word)
    in
    rows context ~surface ~matches)
;;

module Binding = struct
  module Selection_key = struct
    type t =
      { session_ref : P.Session_ref.t
      ; generation : int
      ; attachment : (P.Id.Attachment.t * P.Session.attachment_mode) option
      }
    [@@deriving equal]

    let of_selection (selection : Selection.t) =
      let attachment =
        Option.map selection.attachment ~f:(fun attachment ->
          attachment.id, attachment.mode)
      in
      { session_ref = selection.session_ref
      ; generation = selection.session.generation
      ; attachment
      }
    ;;
  end

  type t =
    { epoch : Epoch.t
    ; initialized_as : P.Initialize.Response.t option
    ; selection : Selection_key.t option
    }

  let of_context (context : Context.t) =
    { epoch = context.epoch
    ; initialized_as = context.initialized_as
    ; selection = Option.map context.selection ~f:Selection_key.of_selection
    }
  ;;

  let equal left right =
    phys_equal left.epoch right.epoch
    && Option.equal phys_equal left.initialized_as right.initialized_as
    && Option.equal Selection_key.equal left.selection right.selection
  ;;
end

let exact_target expected current =
  match expected, current with
  | Navigate (Source (_, expected)), Navigate (Source (_, current)) ->
    Source.equal expected current
  | Control expected, Control current -> Target.equal expected.target current.target
  | Navigate _, Navigate _ -> true
  | Navigate _, Control _ | Control _, Navigate _ -> false
;;

module Invocation = struct
  type t =
    { binding : Binding.t
    ; id : Id.t
    ; argument : string option
    ; expected : resolved
    }

  let same_binding t context = Binding.equal t.binding (Binding.of_context context)

  let current_action t context =
    if same_binding t context
    then
      Result.ok (resolve context t.id t.argument)
      |> Option.filter ~f:(exact_target t.expected)
    else None
  ;;

  let is_control t =
    match t.expected with
    | Control _ -> true
    | Navigate _ -> false
  ;;

  let is_current t context =
    match t.expected with
    | Navigate _ -> Option.is_some (current_action t context)
    | Control _ -> same_binding t context
  ;;
end

module Error = struct
  type t =
    | Empty_command
    | Invalid_command_line
    | Unknown_command
    | Wrong_surface
    | Unexpected_argument of Id.t
    | Unavailable of Unavailable.t
    | Context_changed
    | Service of P.Error.t
  [@@deriving sexp_of]

  let message = function
    | Empty_command -> "Choose or type a command."
    | Invalid_command_line -> "A command must be one UTF-8 line of at most 4096 bytes."
    | Unknown_command -> "Unknown command."
    | Wrong_surface -> "This command is unavailable from this input."
    | Unexpected_argument id -> Id.name id ^ " does not take an argument."
    | Unavailable reason -> Unavailable.message reason
    | Context_changed -> "The command's host, session or available target changed."
    | Service error -> error.message
  ;;
end

module Parsed = struct
  type t =
    | Literal of string
    | Invocation of Invocation.t
end

let select context ~surface id ?argument () =
  match List.find definitions ~f:(fun (metadata, _) -> Id.equal id metadata.id) with
  | None -> Error Error.Unknown_command
  | Some (_, surfaces) when not (on_surface surfaces surface) -> Error Error.Wrong_surface
  | Some (metadata, _) ->
    let open Result.Let_syntax in
    let%bind argument =
      match metadata.argument, argument with
      | _, Some text when not (valid_line text) -> Error Error.Invalid_command_line
      | _, Some text when String.for_all text ~f:is_separator -> Ok None
      | No_arguments, Some _ -> Error (Error.Unexpected_argument id)
      | (No_arguments | Optional_find_query), _ -> Ok argument
    in
    let%map expected =
      resolve context id argument
      |> Result.map_error ~f:(fun reason -> Error.Unavailable reason)
    in
    { Invocation.binding = Binding.of_context context; id; argument; expected }
;;

let prepare context ~surface = function
  | Input.Literal text -> Ok (Parsed.Literal text)
  | Command text when not (valid_line text) -> Error Error.Invalid_command_line
  | Command text ->
    let word, argument = word_and_argument surface text in
    if String.is_empty word
    then Error Error.Empty_command
    else (
      match
        List.find definitions ~f:(fun (metadata, _) ->
          List.mem (names metadata) word ~equal:String.equal)
      with
      | None -> Error Error.Unknown_command
      | Some (metadata, _) ->
        Result.map
          (select context ~surface metadata.id ?argument ())
          ~f:(fun invocation -> Parsed.Invocation invocation))
;;

let select_completion context ~surface ~query id =
  match surface with
  | Surface.Launcher -> Error Error.Wrong_surface
  | (Composer | Terminal) when not (valid_line query) -> Error Error.Invalid_command_line
  | Composer | Terminal ->
    let _, argument = word_and_argument surface query in
    if
      List.exists (complete context ~surface ~query) ~f:(fun row ->
        Id.equal row.metadata.id id)
    then select context ~surface id ?argument ()
    else Error Error.Unknown_command
;;

module Delivery = struct
  type 'a t =
    | Current of 'a
    | Superseded of ('a, P.Error.t) Result.t
end

let dispatch invocation ~current ~run =
  match Invocation.current_action invocation (current ()) with
  | None -> Error Error.Context_changed
  | Some resolved ->
    let action =
      match resolved with
      | Navigate navigation -> Action.Navigate navigation
      | Control { initialized_as; attachment_id; target } ->
        let still_selected () =
          Option.is_some (Invocation.current_action invocation (current ()))
        in
        let guard = Connection.Selection_guard.create ~initialized_as ~still_selected in
        Action.Control { guard; attachment_id; target }
    in
    let result = run action in
    if Invocation.is_current invocation (current ())
    then
      Result.map result ~f:(fun value -> Delivery.Current value)
      |> Result.map_error ~f:(fun error -> Error.Service error)
    else Ok (Delivery.Superseded result)
;;
