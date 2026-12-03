open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module UI = Ochat_desktop_conversation.Conversation_input_view
module Model = Ochat_desktop_conversation.Conversation_input.Approval
module Effect = Bonsai.Effect
module Theme = Ochat_desktop_ui.Desktop_theme

type access =
  { fields : unit -> P.Public.Snapshot.Fields.t option
  ; changed : unit -> unit
  ; receipt_pending : P.Id.Permission.t -> bool
  ; can_respond : P.Permission.t C.Reconnect.Selected.write -> bool
  ; respond :
      P.Permission.t C.Reconnect.Selected.write
      -> apply:((P.Permission.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reveal : P.Id.Permission.t -> unit
  ; notice : title:string -> Theme.tone -> string -> unit
  }

type t =
  { mutable expanded : P.Id.Permission.t option
  ; mutable answering : P.Id.Permission.t option
  ; mutable observed_pending : P.Id.Permission.t list
  }

let create () = { expanded = None; answering = None; observed_pending = [] }
let pending offer = P.Permission.equal_state offer.P.Permission.state Pending

let observe t fields =
  let offers = List.filter (Model.current fields) ~f:pending in
  let live = List.map offers ~f:(fun offer -> offer.P.Permission.id) in
  let observed =
    List.stable_dedup (live @ t.observed_pending) ~compare:P.Id.Permission.compare
  in
  t.observed_pending <- List.take observed 16;
  t.answering
  <- Option.filter t.answering ~f:(fun id ->
       List.mem live id ~equal:P.Id.Permission.equal)
;;

let still_shown access offer ~f =
  Option.exists (access.fields ()) ~f:(fun fields ->
    List.exists (Model.current fields) ~f:(fun candidate ->
      Model.same_offer offer candidate && f candidate))
;;

let permission_request (offer : P.Permission.t) choice =
  C.Reconnect.Selected.Respond_permission
    { id = offer.id; generation = offer.generation; choice; reason = None }
;;

let answer t access offer choice =
  Effect.of_thunk (fun () ->
    let request = permission_request offer choice in
    let still_offered =
      still_shown access offer ~f:(fun candidate -> Model.offers candidate choice)
    in
    if
      still_offered
      && (not (access.receipt_pending offer.id))
      && Option.is_none t.answering
      && access.can_respond request
    then (
      t.answering <- Some offer.id;
      access.changed ();
      access.respond request ~apply:(fun result ->
        let matching_flight =
          Option.exists t.answering ~f:(P.Id.Permission.equal offer.id)
        in
        if matching_flight
        then (
          (match result with
           | Ok (Rejected _ | Uncertain _) | Error _ -> t.answering <- None
           | Ok (Accepted _) -> ());
          (match result with
           | Ok (Controller.Outcome.Accepted _) -> ()
           | Ok (Uncertain _) | Error _ ->
             access.notice
               ~title:"Approval reply unconfirmed"
               Attention
               "Check the original request receipt."
           | Ok (Rejected { code = Already_resolved | Conflict; _ }) ->
             access.notice
               ~title:"Approval changed"
               Attention
               "Review the current host decision."
           | Ok (Rejected _) ->
             access.notice
               ~title:"Approval response rejected"
               Attention
               "Review the current offer and access.");
          access.changed ()))))
;;

let present t access fields =
  let approvals = Model.current fields in
  let pending, terminal =
    List.partition_tf approvals ~f:(fun offer ->
      P.Permission.equal_state offer.state Pending)
  in
  let terminal =
    List.filter terminal ~f:(fun offer ->
      List.mem t.observed_pending offer.id ~equal:P.Id.Permission.equal)
    |> List.max_elt ~compare:(fun first second ->
      let resolved_at (offer : P.Permission.t) =
        Option.value_map offer.resolution ~default:offer.created_at ~f:(fun resolution ->
          resolution.resolved_at)
      in
      P.Timestamp.compare (resolved_at first) (resolved_at second))
  in
  List.map
    (List.take pending 8 @ Option.to_list terminal)
    ~f:(fun request ->
      let is_open () = Option.exists t.expanded ~f:(P.Id.Permission.equal request.id) in
      { UI.request
      ; open_details = is_open ()
      ; toggle_details =
          (fun () ->
            Effect.of_thunk (fun () ->
              if still_shown access request ~f:(fun _ -> true)
              then (
                t.expanded <- (if is_open () then None else Some request.id);
                access.changed ())))
      ; choose =
          (fun choice ->
            let command = permission_request request choice in
            if
              Option.is_none t.answering
              && (not (access.receipt_pending request.id))
              && Model.offers request choice
              && access.can_respond command
            then Some (fun () -> answer t access request choice)
            else None)
      })
;;

let jump access fields =
  List.find (Model.current fields) ~f:pending
  |> Option.map ~f:(fun offer () ->
    Effect.of_thunk (fun () ->
      if still_shown access offer ~f:pending then access.reveal offer.id))
;;
