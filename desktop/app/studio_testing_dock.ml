open! Core
module Service = Studio_testing.Testing_service
module Model = Studio_testing.Testing_model
module Run = Studio_testing.Run_capture
module P = Agent_protocol
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Var = Bonsai.Cont.Expert.Var

module Open_request = struct
  type t =
    { requests : int Var.t
    ; mutable shown : int
    }

  let create () = { requests = Var.create 0; shown = 0 }
  let changes t = Var.value t.requests
  let issue t = Var.set t.requests (Var.get t.requests + 1)

  let take t request =
    if request <= t.shown || request <> Var.get t.requests
    then false
    else (
      t.shown <- request;
      true)
  ;;
end

module Access = struct
  type t =
    { scope : Scope.t
    ; connection : Agent_client.Connection.t
    ; service : Service.t
    ; host_name : string
    ; capture : Run.t option
    ; capture_reason : string
    ; draft_edits_excluded : bool
    ; current : unit -> bool
    ; verify : unit -> (unit, P.Error.t) result
    ; verify_capture : unit -> (unit, P.Error.t) result
    }

  let same_owner t other =
    phys_equal t.service other.service && phys_equal t.connection other.connection
  ;;

  let same_capture t other =
    same_owner t other && Option.equal Run.equal t.capture other.capture
  ;;
end

type t =
  { mutable model : (Access.t * Model.t) option
  ; changes : int Var.t
  }

let create () = { model = None; changes = Var.create 0 }
let changes t = Var.value t.changes

let store t access model =
  t.model <- Some (access, model);
  Var.set t.changes (Var.get t.changes + 1)
;;

let snapshot access = Service.snapshot access.Access.service

let current_model t access =
  let latest = snapshot access in
  Option.value_map t.model ~default:(Model.create latest) ~f:(fun (owner, model) ->
    if Access.same_owner owner access
    then Model.refresh model latest
    else Model.create latest)
;;

let view t ~access ~fixture ~live =
  match access with
  | Error reason -> Model.create_unavailable reason
  | Ok (access : Access.t) ->
    let admission =
      match access.capture with
      | None -> Model.Admission.Unavailable access.capture_reason
      | Some capture ->
        Capture
          { capture; draft_edits_excluded = access.draft_edits_excluded; fixture; live }
    in
    Model.select_capture (current_model t access) admission
;;

let dismiss_live t =
  Effect.of_thunk (fun () ->
    Option.iter t.model ~f:(fun (access, model) ->
      if Option.is_some (Model.review model)
      then store t access (fst (Model.update model Dismiss_live))))
;;

let withdrawn () =
  P.Error.create
    Conflict
    ~message:"The selected Testing capture or runtime changed."
    ~retryable:false
    ()
;;

let still_current access =
  access.Access.current () && Service.Snapshot.online (snapshot access)
;;

let authorize access =
  let open Result.Let_syntax in
  let%bind () = if still_current access then Ok () else Error (withdrawn ()) in
  let%bind () = access.verify () in
  if still_current access then Ok () else Error (withdrawn ())
;;

let start (access : Access.t) ~f ~finish =
  let on_result result =
    Effect.of_thunk (fun () ->
      finish (Result.map_error result ~f:(fun _ -> withdrawn ()) |> Result.join))
  in
  match Scope.start access.scope ~f ~on_result with
  | Ok _ -> ()
  | Error _ -> finish (Error (withdrawn ()))
;;

let receipt_current access link =
  let command = Service.Receipt_link.command_id link in
  still_current access
  && List.exists
       (Service.Snapshot.recent (snapshot access))
       ~f:(fun current ->
         P.Developer_command_id.equal command (Service.Receipt_link.command_id current))
;;

let act t access ~shown ~visible ~selection_current ~verify_live ~on_receipt action =
  let selection_matches () =
    match action with
    | Model.Run_selected | Confirm_live _ -> selection_current ()
    | Select_mode _
    | Dismiss_live
    | Cancel _
    | Read_original _
    | Retry_original _
    | Open_receipt _ -> true
  in
  Effect.bind
    (Effect.of_thunk (fun () ->
       if visible () && still_current access && selection_matches ()
       then (
         let model =
           Model.select_capture (current_model t access) (Model.admission shown)
         in
         let model, command = Model.update model action in
         store t access model;
         command)
       else None))
    ~f:(function
      | None -> Effect.Ignore
      | Some (Show_receipt link) ->
        if visible () && receipt_current access link
        then on_receipt link
        else Effect.Ignore
      | Some (Submit submission) ->
        Effect.of_thunk (fun () ->
          let f () =
            let open Result.Let_syntax in
            let%bind () = authorize access in
            let%bind () = if selection_current () then Ok () else Error (withdrawn ()) in
            let%bind () = access.verify_capture () in
            let%bind () =
              Option.value_map verify_live ~default:(Ok ()) ~f:(fun verify -> verify ())
            in
            if still_current access && selection_current ()
            then Model.Submission.send submission access.service
            else Error (withdrawn ())
          in
          start access ~f ~finish:(fun result ->
            if Option.exists t.model ~f:(fun (owner, _) -> Access.same_owner owner access)
            then (
              let model = current_model t access in
              let snapshot = snapshot access in
              let settled = Model.finish_submission model submission ~result ~snapshot in
              if not (phys_equal settled model) then store t access settled)))
      | Some
          (( Cancel_command lookup
           | Read_original_submit lookup
           | Retry_original_submit lookup ) as command) ->
        Effect.of_thunk (fun () ->
          let f () =
            let open Result.Let_syntax in
            let%bind () = authorize access in
            match command with
            | Cancel_command _ -> Service.cancel access.service lookup
            | Read_original_submit _ -> Service.read_original access.service lookup
            | Retry_original_submit _ -> Service.retry_original access.service lookup
            | Submit _ | Show_receipt _ -> assert false
          in
          start access ~f ~finish:(function
            | Error error when still_current access ->
              store t access (Model.report_error (current_model t access) error)
            | Ok () | Error _ -> ())))
;;
