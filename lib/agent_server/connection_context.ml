open! Core

type transport =
  | In_memory
  | Unix_socket
  | Stdio
  | Http
[@@deriving compare, equal, sexp]

module Authoring_negotiation = struct
  type t =
    { token : unit ref
    ; owner : unit ref
    ; revoked : bool Atomic.t
    ; lease_label : string
    ; enabled_features : string list
    ; max_event_bytes : int option
    }

  let lease_label t = t.lease_label
  let selected t feature = List.mem t.enabled_features feature ~equal:String.equal
end

type subscription =
  | Unsubscribed
  | Legacy_subscription
  | Bounded_subscription

type reservation = { subscription : subscription }

type registration =
  { attachment : Agent_protocol.Session.Attachment.t
  ; history_budget : Agent_protocol.History_budget.t option
  }

type t =
  { connection_id : string
  ; principal : Agent_protocol.Principal.t
  ; actor : Operator_authorization.t
  ; original_actor : Operator_authorization.t option
  ; transport : transport
  ; publish_notification : Agent_protocol.Envelope.t -> unit
  ; max_attachments : int
  ; mutex : Eio.Mutex.t
  ; initialization_mutex : Eio.Mutex.t
  ; authoring_owner : unit ref
  ; mutable initialized : bool
  ; mutable protocol_version : Agent_protocol.Version.t option
  ; mutable authoring_negotiation : Authoring_negotiation.t option
  ; mutable authoring_closed : bool
  ; mutable developer_event_failure : (exn * Stdlib.Printexc.raw_backtrace) option
  ; mutable reserved_attachments : reservation list
  ; mutable used_subscription : subscription
  ; attachments : (Agent_protocol.Id.Attachment.t, registration) Map.Poly.t Atomic.t
  }

let create_authenticated
      ~actor
      ~connection_id
      ~transport
      ~publish_notification
      ~max_attachments
  =
  let principal = Operator_authorization.principal actor in
  if max_attachments <= 0 then invalid_arg "max_attachments must be positive";
  { connection_id
  ; principal
  ; actor
  ; original_actor = Some actor
  ; transport
  ; publish_notification
  ; max_attachments
  ; mutex = Eio.Mutex.create ()
  ; initialization_mutex = Eio.Mutex.create ()
  ; authoring_owner = ref ()
  ; initialized = false
  ; protocol_version = None
  ; authoring_negotiation = None
  ; authoring_closed = false
  ; developer_event_failure = None
  ; reserved_attachments = []
  ; used_subscription = Unsubscribed
  ; attachments = Atomic.make Map.Poly.empty
  }
;;

let create ~connection_id ~principal ~transport ~publish_notification ~max_attachments =
  let context =
    create_authenticated
      ~actor:(Operator_authorization.guarded ~principal ~is_current:(fun () -> false))
      ~connection_id
      ~transport
      ~publish_notification
      ~max_attachments
  in
  { context with original_actor = None }
;;

let principal t = t.principal
let actor t = t.actor
let original_actor t = t.original_actor

let request_actor t actor =
  let actor = Option.value actor ~default:t.actor in
  let principal = Operator_authorization.principal actor in
  if
    Agent_protocol.Id.Principal.equal principal.id t.principal.id
    && String.equal principal.authentication_kind t.principal.authentication_kind
    && Agent_protocol.Scope.Set.equal principal.scopes t.principal.scopes
    && List.equal
         (fun (left_name, left_value) (right_name, right_value) ->
            String.equal left_name right_name && String.equal left_value right_value)
         principal.attributes
         t.principal.attributes
  then Ok actor
  else
    Error
      (Agent_protocol.Error.create
         Permission_denied
         ~message:"request authentication differs from connection authority"
         ~retryable:false
         ())
;;

let initialized t = Eio.Mutex.use_ro t.mutex (fun () -> t.initialized)
let protocol_version t = Eio.Mutex.use_ro t.mutex (fun () -> t.protocol_version)
let authoring_negotiation t = Eio.Mutex.use_ro t.mutex (fun () -> t.authoring_negotiation)

let feature_selected t feature =
  Option.exists (authoring_negotiation t) ~f:(fun lease ->
    Authoring_negotiation.selected lease feature)
;;

let bounded_history_cap t =
  Option.bind (authoring_negotiation t) ~f:(fun negotiation ->
    if Authoring_negotiation.selected negotiation Agent_protocol.History_budget.feature
    then negotiation.max_event_bytes
    else None)
;;

let authoring_closed t = Eio.Mutex.use_ro t.mutex (fun () -> t.authoring_closed)

let close_authoring t =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Option.iter t.authoring_negotiation ~f:(fun negotiation ->
      Atomic.set negotiation.Authoring_negotiation.revoked true);
    t.authoring_closed <- true;
    t.authoring_negotiation <- None)
;;

let record_developer_event_failure t exn backtrace =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    if Option.is_none t.developer_event_failure
    then t.developer_event_failure <- Some (exn, backtrace);
    Option.iter t.authoring_negotiation ~f:(fun negotiation ->
      Atomic.set negotiation.Authoring_negotiation.revoked true);
    t.authoring_closed <- true;
    t.authoring_negotiation <- None)
;;

let take_developer_event_failure t =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    let failure = t.developer_event_failure in
    t.developer_event_failure <- None;
    failure)
;;

let current_authoring_negotiation t negotiation =
  phys_equal t.authoring_owner negotiation.Authoring_negotiation.owner
  && not (Atomic.get negotiation.Authoring_negotiation.revoked)
;;

let has_bounded_subscription t =
  let bounded = function
    | Bounded_subscription -> true
    | Legacy_subscription | Unsubscribed -> false
  in
  bounded t.used_subscription
  || List.exists t.reserved_attachments ~f:(fun (pending : reservation) ->
    bounded pending.subscription)
;;

let with_initialization t f =
  Eio.Mutex.use_ro t.initialization_mutex (fun () ->
    if Eio.Mutex.use_ro t.mutex (fun () -> has_bounded_subscription t)
    then
      Error
        (Agent_protocol.Error.create
           Conflict
           ~retryable:false
           ~message:"connection has a current or pending bounded session subscription"
           ())
    else f ())
;;

let try_mark_initialized
      ?(version = Agent_protocol.Version.current)
      ?(enabled_features = [])
      ?max_event_bytes
      t
  =
  let negotiation =
    { Authoring_negotiation.token = ref ()
    ; owner = t.authoring_owner
    ; revoked = Atomic.make false
    ; lease_label = Agent_protocol.Id.Transaction.(create () |> to_string)
    ; enabled_features
    ; max_event_bytes
    }
  in
  let next_version = Some version in
  let next_negotiation = Some negotiation in
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    if t.authoring_closed || has_bounded_subscription t
    then false
    else (
      Option.iter t.authoring_negotiation ~f:(fun previous ->
        Atomic.set previous.Authoring_negotiation.revoked true);
      t.protocol_version <- next_version;
      t.authoring_negotiation <- next_negotiation;
      t.initialized <- true;
      true))
;;

let mark_initialized ?version ?enabled_features ?max_event_bytes t =
  if not (try_mark_initialized ?version ?enabled_features ?max_event_bytes t)
  then invalid_arg "authoring connection is closed"
;;

let attachment_limit_error () =
  Agent_protocol.Error.create
    Resource_limit
    ~message:"connection attachment limit reached"
    ~retryable:true
    ()
;;

let conflicts ~requested = function
  | Unsubscribed -> false
  | Legacy_subscription ->
    (match requested with
     | Bounded_subscription -> true
     | Unsubscribed | Legacy_subscription -> false)
  | Bounded_subscription ->
    (match requested with
     | Legacy_subscription | Bounded_subscription -> true
     | Unsubscribed -> false)
;;

let reserve_attachment t ~subscription =
  let reserve () =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      let attachments = Atomic.get t.attachments in
      if Map.length attachments + List.length t.reserved_attachments >= t.max_attachments
      then Error (attachment_limit_error ())
      else (
        let conflicts = conflicts ~requested:subscription in
        if
          (* The transport queue can retain frames following detach. A bounded
             subscription owns this physical lane for its lifetime. *)
          conflicts t.used_subscription
          || List.exists t.reserved_attachments ~f:(fun (pending : reservation) ->
            conflicts pending.subscription)
        then
          Error
            (Agent_protocol.Error.create
               Conflict
               ~retryable:false
               ~message:"bounded history requires a dedicated subscribed connection"
               ())
        else (
          let reservation : reservation = { subscription } in
          t.reserved_attachments <- reservation :: t.reserved_attachments;
          Ok reservation)))
  in
  match subscription with
  | Bounded_subscription -> Eio.Mutex.use_ro t.initialization_mutex reserve
  | Unsubscribed | Legacy_subscription -> reserve ()
;;

let remove_reservation t reservation =
  t.reserved_attachments
  <- List.filter t.reserved_attachments ~f:(fun pending ->
       not (phys_equal pending reservation))
;;

let release_attachment_reservation t reservation =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () -> remove_reservation t reservation)
;;

let register_reserved_attachment t reservation ?history_budget attachment =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    if not (List.exists t.reserved_attachments ~f:(phys_equal reservation))
    then invalid_arg "connection attachment registration has no reservation";
    remove_reservation t reservation;
    (match reservation.subscription with
     | Unsubscribed -> ()
     | (Legacy_subscription | Bounded_subscription) as used -> t.used_subscription <- used);
    Atomic.set
      t.attachments
      (Map.set
         (Atomic.get t.attachments)
         ~key:attachment.Agent_protocol.Session.Attachment.id
         ~data:{ attachment; history_budget }))
;;

let remove_attachment t attachment_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Atomic.set t.attachments (Map.remove (Atomic.get t.attachments) attachment_id))
;;

let remove_session_attachments t session_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Atomic.set
      t.attachments
      (Map.filter (Atomic.get t.attachments) ~f:(fun { attachment; _ } ->
         not (Agent_protocol.Id.Session.equal attachment.session_id session_id))))
;;

let owns_attachment t ~session_id ~attachment_id =
  Map.find (Atomic.get t.attachments) attachment_id
  |> Option.exists ~f:(fun { attachment; _ } ->
    Agent_protocol.Id.Session.equal attachment.session_id session_id)
;;

let attachment_history_budget t ~session_id ~attachment_id =
  Option.bind
    (Map.find (Atomic.get t.attachments) attachment_id)
    ~f:(fun { attachment; history_budget } ->
      if Agent_protocol.Id.Session.equal attachment.session_id session_id
      then history_budget
      else None)
;;

let attachments t =
  Map.data (Atomic.get t.attachments) |> List.map ~f:(fun { attachment; _ } -> attachment)
;;

let publish_notification t envelope = t.publish_notification envelope
