open! Core
module P = Agent_protocol
module W = P.Instruction_control
module Package = Instruction_package
module Controls = Agent_client.Instruction_controls
module Effect = Bonsai.Effect

type basis =
  { generation : int
  ; attachment : P.Id.Attachment.t
  ; selection_revision : int64 option
  }
[@@deriving equal]

type access =
  { basis : unit -> basis option
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; idle : unit -> bool
  ; changed : unit -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (Controls.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> (Controls.t -> (W.Receipt.t, P.Error.t) result)
      -> record:((W.Receipt.t, P.Error.t) result -> unit)
      -> apply:((unit, P.Error.t) result -> unit)
      -> unit
  }

type change =
  | Activate of W.Capture.t
  | Remove of W.Request.Remove.change

type attempt =
  { generation : int
  ; revision : int64
  ; key : P.Idempotency_key.t
  ; change : change
  }

type mutation =
  | Clear
  | Submitting of attempt
  | Uncertain of attempt
  | Awaiting of W.Receipt.t

type owner =
  { principal : P.Id.Principal.t
  ; reference : P.Session_ref.t
  ; mutable mutation : mutation
  }

type disclosure =
  | Source
  | Captured
[@@deriving equal]

type review =
  { package : Package.t
  ; capture : W.Capture.t
  }

type preview =
  { package : Package.t
  ; disclosure : disclosure
  ; body : W.Preview.t
  }

type observation =
  | Hidden
  | Loading of basis
  | Rejected of basis * P.Error.t
  | Inspected of basis * W.View.t

type t =
  { owner : owner
  ; mutable observation : observation
  ; mutable discovery : W.Discovery.t option
  ; mutable project : Package.t option
  ; mutable review : review option
  ; mutable preview : preview option
  ; mutable issue : P.Error.t option
  ; mutable request : bool
  ; mutable epoch : int
  }

let own ~principal ~reference = { principal; reference; mutation = Clear }

let has_receipt_custody t =
  match t.mutation with
  | Clear | Awaiting _ -> false
  | Submitting _ | Uncertain _ -> true
;;

let mount owner =
  { owner
  ; observation = Hidden
  ; discovery = None
  ; project = None
  ; review = None
  ; preview = None
  ; issue = None
  ; request = false
  ; epoch = 0
  }
;;

let hide t =
  match t.observation with
  | Hidden -> ()
  | Loading _ | Rejected _ | Inspected _ ->
    t.epoch <- t.epoch + 1;
    t.observation <- Hidden;
    t.discovery <- None;
    t.project <- None;
    t.review <- None;
    t.preview <- None;
    t.issue <- None
;;

let message (error : P.Error.t) =
  match error.code with
  | Method_not_found | Incompatible_protocol ->
    "This runtime does not support instruction packages."
  | Unauthenticated | Permission_denied | Manifest_unauthorized ->
    "The runtime did not authorize access to these instructions."
  | Resource_limit -> "The runtime could not return instructions within its limits."
  | Lease_stale | Interrupted | Server_shutting_down ->
    "Verify the runtime connection to continue."
  | Conflict -> "Instructions changed. Refresh discovery and capture again."
  | _ -> "The runtime could not complete this instruction request."
;;

let unavailable (error : P.Error.t) =
  match error.code with
  | Permission_denied
  | Unauthenticated
  | Manifest_unauthorized
  | Lease_stale
  | Method_not_found
  | Incompatible_protocol -> true
  | _ -> false
;;

let available access = if access.visible () then access.basis () else None

let still_current t access ~epoch basis () =
  Int.equal t.epoch epoch && Option.equal equal_basis (Some basis) (available access)
;;

let inspection t access =
  match t.observation, available access with
  | Inspected (basis, view), Some current when equal_basis basis current ->
    Some (basis, view)
  | _ -> None
;;

let confirmed owner (view : W.View.t) =
  match owner.mutation with
  | Awaiting receipt
    when (not (Int.equal view.generation receipt.generation))
         || Int64.(view.summary.revision >= receipt.revision) -> owner.mutation <- Clear
  | _ -> ()
;;

let loading basis = function
  | Hidden -> false
  | Loading current | Rejected (current, _) | Inspected (current, _) ->
    equal_basis basis current
;;

let rec observe t access =
  match available access with
  | None -> hide t
  | Some basis when loading basis t.observation -> ()
  | Some basis ->
    hide t;
    if not t.request
    then (
      t.request <- true;
      t.observation <- Loading basis;
      let still_selected = still_current t access ~epoch:t.epoch basis in
      access.read ~still_selected Controls.inspect ~apply:(fun result ->
        t.request <- false;
        if still_selected ()
        then (
          t.observation
          <- (match result with
              | Ok view
                when Int.equal view.generation basis.generation
                     && Option.for_all basis.selection_revision ~f:(fun revision ->
                       Int64.(view.summary.revision >= revision))
                     && P.Id.Session.equal
                          view.session_id
                          (P.Session_ref.session_id t.owner.reference) ->
                confirmed t.owner view;
                Inspected (basis, view)
              | Ok _ ->
                Rejected
                  (basis, P.Error.invalid_request "The selected instruction view changed.")
              | Error error -> Rejected (basis, error));
          access.changed ())
        else observe t access))
;;

let with_inspection t access run =
  if not t.request
  then Option.iter (inspection t access) ~f:(fun (basis, view) -> run basis view)
;;

let read t access basis action ~success =
  t.request <- true;
  t.issue <- None;
  let still_selected = still_current t access ~epoch:t.epoch basis in
  access.read ~still_selected action ~apply:(fun result ->
    t.request <- false;
    if still_selected ()
    then (
      (match result with
       | Ok value -> success value
       | Error error when unavailable error ->
         hide t;
         t.observation <- Rejected (basis, error)
       | Error error ->
         if P.Error.equal_code error.code Conflict
         then (
           t.preview <- None;
           t.review <- None);
         t.issue <- Some error);
      access.changed ())
    else observe t access);
  access.changed ()
;;

let permits (view : W.View.t) action =
  List.mem view.permitted_actions action ~equal:W.Action.equal
;;

let packages t (view : W.View.t) =
  let offered =
    Option.to_list t.project
    @ Option.value_map t.discovery ~default:[] ~f:(fun discovery ->
      List.map (W.Discovery.members discovery) ~f:(fun member -> Package.Skill member))
  in
  offered
  @ List.filter (Package.selected view) ~f:(fun pinned ->
    not (List.exists offered ~f:(Package.same_identity pinned)))
;;

let offered t view package = List.exists (packages t view) ~f:(Package.equal package)

let refresh t access =
  Effect.of_thunk (fun () ->
    match t.observation, available access with
    | Rejected _, Some _ ->
      hide t;
      observe t access;
      access.changed ()
    | _ ->
      with_inspection t access (fun basis view ->
        if permits view Refresh
        then (
          t.preview <- None;
          t.review <- None;
          t.discovery <- None;
          t.project <- None;
          let scan controls =
            let open Result.Let_syntax in
            let%bind grants = Controls.refresh controls ~selection:None in
            match W.Discovery.roots grants with
            | [] -> Ok grants
            | roots -> Controls.refresh controls ~selection:(Some (Skills roots))
          in
          read t access basis scan ~success:(fun discovery ->
            t.discovery <- Some discovery))))
;;

let discover_project t access root =
  Effect.of_thunk (fun () ->
    with_inspection t access (fun basis view ->
      let roots = Option.value_map t.discovery ~default:[] ~f:W.Discovery.roots in
      if permits view Refresh && List.mem roots root ~equal:W.Root_id.equal
      then (
        t.preview <- None;
        t.review <- None;
        t.project <- None;
        let selection = W.Selection.Project { root; scope = None } in
        let discover controls =
          let open Result.Let_syntax in
          let%bind found = Controls.refresh controls ~selection:(Some selection) in
          match W.Discovery.members found with
          | [] -> Ok None
          | members ->
            let%map source = W.Source_request.create ~selection ~members in
            Some (Package.Project source)
        in
        read t access basis discover ~success:(fun project -> t.project <- project))))
;;

let capture_source controls source =
  let%bind.Result captured = Controls.capture controls source in
  if Package.same_source source captured.source
  then Ok captured
  else Error (P.Error.invalid_request "The runtime returned a different capture.")
;;

let capture t access package =
  Effect.of_thunk (fun () ->
    with_inspection t access (fun basis view ->
      if permits view Capture && offered t view package
      then (
        t.preview <- None;
        t.review <- None;
        let capture controls =
          let%bind.Result source = Package.activation package view in
          capture_source controls source
        in
        read t access basis capture ~success:(fun capture ->
          t.review <- Some { package; capture }))))
;;

let is_disclosure preview disclosure package (member : W.Member.t) =
  equal_disclosure preview.disclosure disclosure
  && Package.equal preview.package package
  && W.Member.equal preview.body.member member
;;

let reviewed t package =
  Option.filter t.review ~f:(fun review -> Package.equal review.package package)
;;

let disclose t access disclosure package member =
  Effect.of_thunk (fun () ->
    with_inspection t access (fun basis view ->
      let exact =
        Option.exists t.preview ~f:(fun preview ->
          is_disclosure preview disclosure package member)
      in
      t.preview <- None;
      if exact
      then access.changed ()
      else if
        permits view Inspect
        && offered t view package
        && List.mem (Package.members package) member ~equal:W.Member.equal
      then (
        let preview controls =
          let open Result.Let_syntax in
          let%bind capture =
            match disclosure with
            | Source ->
              let%bind source = Package.source package in
              capture_source controls source
            | Captured ->
              Result.of_option
                (Option.map (reviewed t package) ~f:(fun review -> review.capture))
                ~error:
                  (P.Error.invalid_request "Capture these instructions before reading.")
          in
          Controls.preview controls ~expected_generation:basis.generation capture ~member
        in
        read t access basis preview ~success:(fun body ->
          t.preview <- Some { package; disclosure; body }))))
;;

let can_change access view action =
  access.writer () && access.idle () && permits view action
;;

let wire (attempt : attempt) controls =
  match attempt.change with
  | Activate capture ->
    Controls.activate
      controls
      ~expected_generation:attempt.generation
      ~expected_revision:attempt.revision
      ~key:attempt.key
      capture
  | Remove change ->
    Controls.remove
      controls
      ~expected_generation:attempt.generation
      ~expected_revision:attempt.revision
      ~key:attempt.key
      change
;;

let unresolved (error : P.Error.t) =
  match error.code with
  | Interrupted -> error.retryable
  | Persistence_error | Internal_error | Journal_corrupt -> true
  | _ -> false
;;

let pending = function
  | Clear -> false
  | Submitting _ | Uncertain _ | Awaiting _ -> true
;;

let wire_receipt owner attempt (receipt : W.Receipt.t) =
  if
    P.Id.Principal.equal owner.principal receipt.principal_id
    && P.Id.Session.equal (P.Session_ref.session_id owner.reference) receipt.session_id
    && P.Idempotency_key.equal attempt.key receipt.key
    && Int.equal attempt.generation receipt.generation
    && Int64.(attempt.revision < max_value && succ attempt.revision = receipt.revision)
  then Ok receipt
  else
    Error
      (P.Error.create
         Internal_error
         ~message:"The runtime returned a different instruction receipt."
         ~retryable:false
         ())
;;

let mutate t access basis attempt ~retrying =
  t.owner.mutation <- Submitting attempt;
  t.issue <- None;
  t.review <- None;
  t.preview <- None;
  let still_reviewing = still_current t access ~epoch:t.epoch basis in
  let still_selected () = still_reviewing () && access.writer () && access.idle () in
  access.write
    ~still_selected
    (fun controls ->
       let%bind.Result receipt = wire attempt controls in
       wire_receipt t.owner attempt receipt)
    ~record:(fun result ->
      t.owner.mutation
      <- (match result with
          | Ok receipt -> Awaiting receipt
          | Error error when unresolved error || retrying -> Uncertain attempt
          | Error _ -> Clear);
      access.changed ())
    ~apply:(fun result ->
      if still_reviewing ()
      then (
        match result with
        | Ok () ->
          hide t;
          observe t access;
          access.changed ()
        | Error error ->
          t.issue <- Some error;
          access.changed ()));
  access.changed ()
;;

let new_attempt t access basis (view : W.View.t) change =
  match P.Id.Transaction.(create () |> to_string) |> P.Idempotency_key.of_string with
  | Ok key ->
    mutate
      t
      access
      basis
      { generation = basis.generation; revision = view.summary.revision; key; change }
      ~retrying:false
  | Error error ->
    t.issue <- Some error;
    access.changed ()
;;

let activate t access package =
  Effect.of_thunk (fun () ->
    with_inspection t access (fun basis view ->
      if (not (pending t.owner.mutation)) && can_change access view Activate
      then
        Option.iter (reviewed t package) ~f:(fun review ->
          new_attempt t access basis view (Activate review.capture))))
;;

let remove t access package =
  Effect.of_thunk (fun () ->
    with_inspection t access (fun basis view ->
      if
        (not (pending t.owner.mutation))
        && can_change access view Remove
        && List.exists (Package.selected view) ~f:(Package.equal package)
      then new_attempt t access basis view (Remove (Package.removal package))))
;;

let retry t access =
  Effect.of_thunk (fun () ->
    with_inspection t access (fun basis view ->
      match t.owner.mutation with
      | Uncertain attempt when Int.equal attempt.generation basis.generation ->
        let action =
          match attempt.change with
          | Activate _ -> W.Action.Activate
          | Remove _ -> W.Action.Remove
        in
        if can_change access view action then mutate t access basis attempt ~retrying:true
      | _ -> ()))
;;

type card =
  { offered : Package.t
  ; selected : Package.t option
  ; captured : W.Capture.t option
  ; discovered : bool
  ; source_preview : W.Preview.t option
  ; captured_preview : W.Preview.t option
  }

type ready =
  { cards : card list
  ; roots : W.Root_id.t list
  ; selected_revision : int64
  ; skipped : int
  ; can_refresh : bool
  ; can_preview : bool
  ; can_capture : bool
  ; can_activate : bool
  ; can_remove : bool
  ; can_retry : bool
  ; guidance : string option
  ; issue : string option
  }

type presentation =
  | Checking
  | Unavailable of
      { message : string
      ; can_retry : bool
      }
  | Ready of ready

let present t access =
  match inspection t access with
  | None ->
    (match t.observation, available access with
     | Rejected (basis, error), Some current when equal_basis basis current ->
       let can_retry =
         match error.code with
         | Method_not_found | Incompatible_protocol -> false
         | _ -> true
       in
       Unavailable { message = message error; can_retry }
     | _ -> Checking)
  | Some (basis, view) ->
    let selected = Package.selected view in
    let preview package disclosure =
      Option.filter t.preview ~f:(fun preview ->
        Package.equal package preview.package
        && equal_disclosure disclosure preview.disclosure)
      |> Option.map ~f:(fun preview -> preview.body)
    in
    let cards =
      List.map (packages t view) ~f:(fun package ->
        { offered = package
        ; selected = List.find selected ~f:(Package.same_identity package)
        ; captured = Option.map (reviewed t package) ~f:(fun review -> review.capture)
        ; discovered =
            Option.exists t.project ~f:(Package.equal package)
            || Option.exists t.discovery ~f:(fun discovery ->
              List.exists (W.Discovery.members discovery) ~f:(fun member ->
                Package.equal package (Skill member)))
        ; source_preview = preview package Source
        ; captured_preview = preview package Captured
        })
    in
    let guidance =
      match t.owner.mutation with
      | Submitting _ -> Some "Applying the reviewed instruction change…"
      | Uncertain _ -> Some "The original change is unresolved. Retry that exact change."
      | Awaiting _ -> Some "Waiting for the effective selection from the runtime…"
      | Clear when not (access.writer ()) ->
        Some "Changing the selection requires a current writer attachment."
      | Clear when not (access.idle ()) ->
        Some "Wait for the current turn and any approval to finish."
      | Clear -> None
    in
    let affordance action =
      (not t.request) && (not (pending t.owner.mutation)) && can_change access view action
    in
    Ready
      { cards
      ; roots = Option.value_map t.discovery ~default:[] ~f:W.Discovery.roots
      ; selected_revision = view.summary.revision
      ; skipped =
          Option.value_map t.discovery ~default:0 ~f:(fun found ->
            List.length (W.Discovery.issues found))
      ; can_refresh = (not t.request) && permits view Refresh
      ; can_preview = (not t.request) && permits view Inspect
      ; can_capture = (not t.request) && permits view Capture
      ; can_activate = affordance Activate
      ; can_remove = affordance Remove
      ; can_retry =
          ((not t.request)
           &&
           match t.owner.mutation with
           | Uncertain attempt when Int.equal attempt.generation basis.generation ->
             can_change
               access
               view
               (match attempt.change with
                | Activate _ -> Activate
                | Remove _ -> Remove)
           | _ -> false)
      ; guidance
      ; issue = Option.map t.issue ~f:message
      }
;;
