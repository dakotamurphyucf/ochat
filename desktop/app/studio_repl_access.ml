open! Core
module Repl = Studio_repl.Repl_service
module Capture = Studio_testing.Run_capture
module Protocol = Agent_protocol
module Scope = Gpuio_eio.Scope
module Error = Agent_protocol.Error
module Services = Studio_host_services

type binding =
  { scope : Scope.t
  ; host_name : string
  ; services : Services.t
  ; current : unit -> bool
  ; verify : unit -> (unit, Error.t) result
  }

type origin =
  { runtime : Ochat_desktop_session.Session_runtime.t
  ; resolve : unit -> binding option
  ; permits_offline_view : unit -> bool
  ; host_name : string
  ; can_reconnect : unit -> bool
  ; reconnect : unit -> unit Bonsai.Effect.t
  }

type trace_capture =
  { trace_run : Capture.t
  ; working_copy : (int * Studio_workspace_files.Workspace_saved_capture.t) option
  }

type selection =
  { binding : binding
  ; origin : origin
  ; capture : Capture.t option
  ; capture_reason : string
  ; verify_capture : unit -> (unit, Error.t) result
  ; trace_source : Agent_client.Connection.t -> trace_capture option
  }

module Access = struct
  module Service = Repl

  type t =
    { scope : Scope.t
    ; connection : Agent_client.Connection.t
    ; service : Service.t
    ; host_name : string
    ; capture : Capture.t option
    ; capture_reason : string
    ; current : unit -> bool
    ; verify : unit -> (unit, Error.t) result
    ; verify_capture : unit -> (unit, Error.t) result
    ; dispatch :
        admit:(unit -> bool)
        -> Service.Action.t
        -> (Service.acknowledgement, Error.t) result
    }

  let perform ?(admit = fun () -> true) t = t.dispatch ~admit
end

type retirement = unit ref

type owner =
  { origin : origin
  ; service : Repl.t
  ; retirement : retirement
  ; mutable revoked : bool
  ; trace_source : Agent_client.Connection.t -> trace_capture option
  }

type released =
  { retirement : retirement
  ; custody :
      (Protocol.Id.Server.t * Protocol.Id.Principal.t * string)
      * Protocol.Idempotency_key.t list
  }

type t =
  { mutable owner : owner option
  ; mutable released : released list
  }

let create () = { owner = None; released = [] }

let owner t =
  Option.filter t.owner ~f:(fun owner -> owner.revoked || Repl.owns_console owner.service)
;;

let can_reconnect t =
  Option.map (owner t) ~f:(fun owner ->
    (not owner.revoked) && owner.origin.can_reconnect ())
;;

let reconnect t =
  Option.map (owner t) ~f:(fun owner ->
    if owner.revoked then Bonsai.Effect.Ignore else owner.origin.reconnect ())
;;

let revoke t runtime =
  Option.iter (owner t) ~f:(fun owner ->
    if phys_equal owner.origin.runtime runtime then owner.revoked <- true)
;;

let retired_owner t = Option.filter (owner t) ~f:(fun owner -> owner.revoked)

let retirement t =
  Option.map (retired_owner t) ~f:(fun (owner : owner) -> owner.retirement)
;;

let retained_keys t retirement =
  Option.value_map
    (List.find t.released ~f:(fun item -> phys_equal retirement item.retirement))
    ~default:[]
    ~f:(fun item -> snd item.custody)
;;

let release_metadata t retirement =
  let open Option.Let_syntax in
  let%bind owner = retired_owner t in
  let%bind () = Option.some_if (phys_equal retirement owner.retirement) () in
  let keys = Repl.unresolved_keys owner.service in
  let total =
    List.sum (module Int) t.released ~f:(fun item -> List.length (snd item.custody))
  in
  let%map () =
    Option.some_if
      (List.length keys <= Agent_client.Developer_repl_connection.maximum_pending - total)
      ()
  in
  let { Protocol.Initialize.Response.server_id; principal; _ } =
    Repl.receipt_origin owner.service
  in
  { retirement; custody = (server_id, principal.id, principal.authentication_kind), keys }
;;

let can_release t retirement = Option.is_some (release_metadata t retirement)

let release t retirement =
  match release_metadata t retirement with
  | None -> false
  | Some item ->
    if not (List.is_empty (snd item.custody)) then t.released <- item :: t.released;
    t.owner <- None;
    true
;;

let offline_view t =
  Option.bind (owner t) ~f:(fun owner ->
    Option.some_if
      ((not owner.revoked)
       && owner.origin.permits_offline_view ()
       && not (Repl.Snapshot.online (Repl.snapshot owner.service)))
      (owner.service, owner.origin.host_name))
;;

let original_trace t (access : Access.t) =
  Option.bind (owner t) ~f:(fun owner ->
    if phys_equal owner.service access.service && access.current ()
    then owner.trace_source access.connection
    else None)
;;

let service services =
  Option.filter (Services.repl services) ~f:(fun service ->
    Repl.Snapshot.online (Repl.snapshot service))
;;

let unavailable message = Error.create Interrupted ~message ~retryable:true ()

let make (binding : binding) ~service ~capture ~capture_reason ~verify_capture ~admit =
  let dispatch ~admit:still_selected (action : Repl.Action.t) =
    let verify () =
      let open Result.Let_syntax in
      let%bind () = binding.verify () in
      match action with
      | Create selection ->
        if Option.exists capture ~f:(Repl.Selection.uses_capture selection)
        then verify_capture ()
        else Error (unavailable "The selected REPL capture changed.")
      | Submit _ | Run_task _ | Reset _ | Close _ -> Ok ()
    in
    Services.perform_repl
      binding.services
      ~service
      ~current:binding.current
      ~verify
      ~admit:(fun () -> still_selected () && admit action)
      action
  in
  { Access.scope = binding.scope
  ; connection = Services.connection binding.services
  ; service
  ; host_name = binding.host_name
  ; capture
  ; capture_reason
  ; current = binding.current
  ; verify = binding.verify
  ; verify_capture
  ; dispatch
  }
;;

let existing t original selected =
  let open Result.Let_syntax in
  let unavailable_message = "Reconnect the original runtime to recover its REPL." in
  let resolve () =
    if original.revoked
    then None
    else
      Option.filter (original.origin.resolve ()) ~f:(fun binding ->
        Option.exists (service binding.services) ~f:(phys_equal original.service))
  in
  let%bind binding = resolve () |> Result.of_option ~error:unavailable_message in
  let current () =
    binding.current ()
    && Option.exists (owner t) ~f:(phys_equal original)
    && Option.exists (resolve ()) ~f:(fun next ->
      phys_equal next.services binding.services)
  in
  if not (current ())
  then Error unavailable_message
  else (
    let capture =
      Result.ok selected
      |> Option.filter ~f:(fun selection ->
        phys_equal selection.binding.services binding.services)
      |> Option.bind ~f:(fun selection -> selection.capture)
    in
    Ok
      (make
         { binding with current }
         ~service:original.service
         ~capture
         ~capture_reason:"Close this REPL before opening the selected capture."
         ~verify_capture:(fun () -> Error (unavailable "Close the original REPL first."))
         ~admit:(function
           | Create _ -> false
           | Submit _ | Run_task _ | Reset _ | Close _ -> true)))
;;

let access t ~selected =
  let open Result.Let_syntax in
  match owner t with
  | Some original when original.revoked ->
    Error "The original named runtime approval was retired."
  | Some original -> existing t original selected
  | None ->
    let%bind selection = selected in
    let%map service =
      service selection.binding.services
      |> Result.of_option ~error:"The selected runtime has no authorized REPL service."
    in
    let admit = function
      | Repl.Action.Create _ when Option.is_none (owner t) ->
        t.owner
        <- Some
             { origin = selection.origin
             ; service
             ; retirement = ref ()
             ; revoked = false
             ; trace_source = selection.trace_source
             };
        true
      | Create _ | Submit _ | Run_task _ | Reset _ | Close _ -> false
    in
    make
      selection.binding
      ~service
      ~capture:selection.capture
      ~capture_reason:selection.capture_reason
      ~verify_capture:selection.verify_capture
      ~admit
;;
