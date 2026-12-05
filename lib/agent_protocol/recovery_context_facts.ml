open! Core
module J = Json_codec
module W = Recovery_wire
module Scope = Recovery_window.Scope
module Citation = Recovery_window.Citation
module Basis = Recovery_rollover_control.Basis
module Receipt = Recovery_rollover_control.Receipt

let feature = "recovery.context_facts"
let method_name = "session.recovery.context_facts"
let max_envelope_bytes = 8192
let limits = W.limits ~max_bytes:max_envelope_bytes ~max_fields:100 ~max_nodes:200
let invalid message = Error (Protocol_error.invalid_request message)
let admit json = Result.map (W.measure ~limits json) ~f:ignore
let number n = `Number (Int.to_string n)

let optional name encode value =
  Option.to_list (Option.map value ~f:(fun x -> name, encode x))
;;

type t =
  { session : Session_ref.t
  ; generation : int
  }

let create session ~generation =
  if generation < 0
  then invalid "invalid context facts generation"
  else Ok { session; generation }
;;

let to_json t =
  `Object [ "session", Session_ref.to_json t.session; "generation", number t.generation ]
;;

let of_json json =
  let open Result.Let_syntax in
  let%bind () = admit json in
  let%bind fields = W.fields json [ "session"; "generation" ] in
  let%bind session =
    J.required_as fields "session" (fun json ->
      let%bind _ = W.fields json [ "server_id"; "session_id" ] in
      Session_ref.of_json json)
  in
  let%bind generation =
    J.required_as fields "generation" (J.bounded_int ~min:0 ~max:Int.max_value)
  in
  create session ~generation
;;

module Target = struct
  type t =
    { citation : Citation.t
    ; ordinal : int
    ; excerpt : Recovery_text_range.t option
    }

  let valid_excerpt citation (excerpt : Recovery_text_range.t) =
    Citation.equal citation excerpt.citation
    && Option.is_none excerpt.preparation_revision
    && Int.equal excerpt.start 0
    && excerpt.stop > 0
    && Int.equal excerpt.max_bytes History_text.default_slice_bytes
  ;;

  let create citation ~ordinal ~excerpt =
    match Citation.version citation with
    | Canonical _
      when ordinal >= 0
           && ordinal < Recovery_window.max_members
           && Option.for_all excerpt ~f:(valid_excerpt citation) ->
      Ok { citation; ordinal; excerpt }
    | Canonical _ | Effective _ -> invalid "invalid context checkpoint target"
  ;;

  let to_json t =
    `Object
      ([ "citation", Citation.to_json t.citation; "ordinal", number t.ordinal ]
       @ optional "excerpt" Recovery_text_range.to_json t.excerpt)
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "citation"; "ordinal"; "excerpt" ] in
    let%bind citation = J.required_as fields "citation" Citation.of_json in
    let%bind ordinal =
      J.required_as
        fields
        "ordinal"
        (J.bounded_int ~min:0 ~max:(Recovery_window.max_members - 1))
    in
    let%bind excerpt = J.optional_as fields "excerpt" Recovery_text_range.of_json in
    create citation ~ordinal ~excerpt
  ;;
end

module Reply = struct
  type request = t

  type current =
    { basis : Basis.t
    ; message_count : int option
    }

  type previous =
    { scope : Scope.t
    ; expired : bool
    ; message_count : int option
    }

  type commit =
    { receipt : Receipt.t
    ; target : Target.t option
    }

  type view =
    | Unavailable
    | Available of
        { current : current
        ; previous : previous option
        ; commit : commit option
        }

  type t =
    { request : request
    ; view : view
    }

  let request_to_json = to_json
  let request_of_json = of_json

  let belongs (request : request) scope =
    Session_ref.equal request.session (Scope.session scope)
    && Int.equal request.generation (Scope.generation scope)
  ;;

  let valid_count =
    Option.for_all ~f:(fun n -> n >= 0 && n <= Recovery_window.max_members)
  ;;

  let valid_commit (current : current) (previous : previous option) commit =
    match previous, commit.receipt.outcome with
    | Some previous, Committed { successor; cut_revision; quality }
      when Scope.equal previous.scope commit.receipt.expected.scope
           && Scope.equal current.basis.scope successor
           && Int64.(cut_revision <= current.basis.revision) ->
      Option.for_all commit.target ~f:(fun target ->
        (not previous.expired)
        && (match quality with
            | Checkpointed -> true
            | Archive_only_missing_checkpoint | Archive_only_unavailable_checkpoint ->
              false)
        && Scope.equal previous.scope (Citation.scope target.citation))
    | _ -> false
  ;;

  let create request view =
    let valid =
      match view with
      | Unavailable -> true
      | Available { current; previous; commit } ->
        belongs request current.basis.scope
        && valid_count current.message_count
        && Option.for_all previous ~f:(fun previous ->
          belongs request previous.scope
          && (not (Scope.equal current.basis.scope previous.scope))
          && valid_count previous.message_count
          && ((not previous.expired) || Option.is_none previous.message_count))
        && Option.for_all commit ~f:(valid_commit current previous)
    in
    if valid then Ok { request; view } else invalid "invalid context window facts"
  ;;

  let current_to_json (t : current) =
    `Object
      (("basis", Basis.to_json t.basis) :: optional "message_count" number t.message_count)
  ;;

  let previous_to_json t =
    `Object
      ([ "scope", Scope.to_json t.scope
       ; ("expired", if t.expired then `True else `False)
       ]
       @ optional "message_count" number t.message_count)
  ;;

  let commit_to_json t =
    `Object
      (("receipt", Receipt.to_json t.receipt) :: optional "target" Target.to_json t.target)
  ;;

  let to_json t =
    let view =
      match t.view with
      | Unavailable -> `Null
      | Available { current; previous; commit } ->
        `Object
          (("current", current_to_json current)
           :: (optional "previous" previous_to_json previous
               @ optional "commit" commit_to_json commit))
    in
    `Object [ "request", request_to_json t.request; "view", view ]
  ;;

  let count fields =
    J.optional_as
      fields
      "message_count"
      (J.bounded_int ~min:0 ~max:Recovery_window.max_members)
  ;;

  let current_of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "basis"; "message_count" ] in
    let%bind basis = J.required_as fields "basis" Basis.of_json in
    let%map message_count = count fields in
    { basis; message_count }
  ;;

  let previous_of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "scope"; "expired"; "message_count" ] in
    let%bind scope = J.required_as fields "scope" Scope.of_json in
    let%bind expired = J.required_as fields "expired" J.bool in
    let%map message_count = count fields in
    { scope; expired; message_count }
  ;;

  let commit_of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "receipt"; "target" ] in
    let%bind receipt = J.required_as fields "receipt" Receipt.of_json in
    let%map target = J.optional_as fields "target" Target.of_json in
    { receipt; target }
  ;;

  let view_of_json = function
    | `Null -> Ok Unavailable
    | json ->
      let open Result.Let_syntax in
      let%bind fields = W.fields json [ "current"; "previous"; "commit" ] in
      let%bind current = J.required_as fields "current" current_of_json in
      let%bind previous = J.optional_as fields "previous" previous_of_json in
      let%map commit = J.optional_as fields "commit" commit_of_json in
      Available { current; previous; commit }
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind () = admit json in
    let%bind fields = W.fields json [ "request"; "view" ] in
    let%bind request = J.required_as fields "request" request_of_json in
    let%bind view = J.required_as fields "view" view_of_json in
    create request view
  ;;

  let validate t ~request =
    if
      Session_ref.equal t.request.session request.session
      && Int.equal t.request.generation request.generation
    then Ok ()
    else invalid "context facts belong to a different selected session generation"
  ;;
end
