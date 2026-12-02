open! Core
module P = Agent_protocol
module Creation = Desktop_setup.Creation
module Origin = Desktop_session_pool.Origin

type destination =
  { host : Borrowed_host.t
  ; reference : P.Session_ref.t
  }

type opened =
  { session : Desktop_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  }

type t =
  { clock : Eio_unix.Stdenv.base
  ; runtimes : Borrowed_runtimes.t
  ; mutable destinations : destination list
  ; mutable pending_creates : (Origin.t * Creation.t) list
  }

let create ~env ~scope =
  { clock = env
  ; runtimes = Borrowed_runtimes.create ~env ~scope
  ; destinations = []
  ; pending_creates = []
  }
;;

let profiles_changed t = Borrowed_runtimes.request_refresh t.runtimes

let watch t ~revoked ~confirmed ~unavailable =
  Borrowed_runtimes.watch t.runtimes ~revoked ~confirmed ~unavailable
;;

let find t reference =
  List.find t.destinations ~f:(fun destination ->
    P.Session_ref.equal destination.reference reference)
;;

let remember t (destination : destination) =
  let rest =
    List.filter t.destinations ~f:(fun item ->
      not (P.Session_ref.equal item.reference destination.reference))
  in
  t.destinations <- List.take (destination :: rest) Desktop_drafts.capacity
;;

let is_current t (destination : destination) =
  Option.exists (find t destination.reference) ~f:(fun stored ->
    phys_equal stored.host destination.host)
;;

let interrupted () =
  P.Error.create
    Interrupted
    ~message:"The originating Library selection is no longer active."
    ~retryable:false
    ()
;;

let admission still_selected () =
  if still_selected () then Ok () else Error (interrupted ())
;;

let features =
  P.Inference_query.Features.all
  @ [ P.History_budget.feature; P.Session_lifecycle.Observed_attach.feature ]
;;

let with_selection t target ~still_selected ~f =
  let open Result.Let_syntax in
  let%bind host =
    Borrowed_runtimes.open_
      t.runtimes
      (Borrowed_target.profile target)
      ~features
      ~still_selecting:still_selected
  in
  let%map opened = f host in
  host, opened
;;

let check_creation t origin original =
  let receipt, still_current = Creation.check original in
  let clear () =
    t.pending_creates
    <- List.filter t.pending_creates ~f:(fun (key, _) -> not (Origin.equal key origin))
  in
  match receipt with
  | Creation.Created { session; reference; agent; workspace } when still_current () ->
    clear ();
    Ok { session; reference; agent; workspace }
  | Failed failure ->
    clear ();
    Error failure
  | Created _ -> Error (interrupted ())
  | Unknown failure -> Error failure
;;

let open_choice t host ~still_selected ~selection ~agent ~workspace ~creating =
  let origin = Borrowed_host.origin host in
  let open Result.Let_syntax in
  let%bind () = admission still_selected () in
  let pending =
    Option.some_if
      creating
      (List.find_map t.pending_creates ~f:(fun (key, original) ->
         Option.some_if (Origin.equal origin key) original))
    |> Option.join
  in
  match pending with
  | Some original -> check_creation t origin original
  | None when creating && List.length t.pending_creates >= Desktop_drafts.capacity ->
    Error
      (P.Error.invalid_request
         "Check existing unconfirmed creation requests before creating another session.")
  | None ->
    (match
       Creation.select
         (Borrowed_host.runtime host)
         ~clock:(Eio.Stdenv.clock t.clock)
         ~selection
         ~mode:Read_write
         ~can_dispatch:(admission still_selected)
         ()
     with
     | Error _ as failure -> failure
     | Ok (Selected (session, reference)) -> Ok { session; reference; agent; workspace }
     | Ok (Pending (session, pending)) ->
       t.pending_creates
       <- (origin, Creation.original session pending ~agent ~workspace)
          :: t.pending_creates;
       Error
         (P.Error.create
            Interrupted
            ~message:
              "Creation outcome unknown. Check the original receipt before trying again."
            ~retryable:true
            ()))
;;

let select t host target ~still_selected =
  let%bind.Result { Borrowed_target.selection; agent; workspace } =
    Borrowed_target.choice target
  in
  let creating = Option.is_none (Borrowed_target.reference target) in
  let%bind.Result opened =
    open_choice t host ~still_selected ~selection ~agent ~workspace ~creating
  in
  if creating || Option.is_some (Desktop_session.current opened.session)
  then Ok opened
  else (
    let failure =
      match
        Option.map
          (Desktop_session.state opened.session)
          ~f:Desktop_session.Controller.State.view
      with
      | Some (Unattached (_, Some error) | Access_fenced error | Failed error) -> error
      | _ -> interrupted ()
    in
    if
      Desktop_session.Controller.has_receipt_custody
        (Desktop_session.controller opened.session)
    then Ok opened
    else (
      Desktop_session.close opened.session;
      Error failure))
;;

let reopen t (destination : destination) ~expected ~agent ~workspace ~still_selected =
  open_choice
    t
    destination.host
    ~still_selected
    ~selection:(Attach_verified expected)
    ~agent
    ~workspace
    ~creating:false
;;
