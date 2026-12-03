open! Core
module Protocol = Agent_protocol
module Developer = Protocol.Developer_common
module Context = Protocol.Authoring.Context

module Source = struct
  type t =
    | Saved
    | Published of Protocol.Id.Authoring_bundle.t
  [@@deriving equal, sexp_of]
end

module Selection = struct
  type t =
    | Project
    | Script of Protocol.Authoring.Analysis.Target.selector
  [@@deriving equal, sexp_of]
end

module Summary = struct
  type t =
    { host : Protocol.Id.Server.t
    ; source : Source.t
    ; basis : Chatml_source.Digest.t
    ; environment : string
    ; target : Developer.Target.t
    ; entrypoint : string
    }
  [@@deriving equal, sexp_of]
end

type t =
  { authoring : Agent_client.Authoring.t
  ; expected : Context.Expected.t
  ; selection : Selection.t
  ; summary : Summary.t
  }

let conflict message = Error (Protocol.Error.create Conflict ~message ~retryable:false ())

let create ~authoring ~context ~selection ~target ~entrypoint =
  let expected = Context.Expected.of_view context in
  if
    (not (Int.equal expected.generation 0))
    || not (Agent_client.Authoring.is_current_context authoring expected)
  then conflict "Testing requires a current, unedited capture on its authoring connection"
  else
    let open Result.Let_syntax in
    let%bind source, environment =
      match Context.origin context, Context.basis context, selection with
      | Host_project _, Project { selection; _ }, Selection.Project ->
        Ok (Source.Saved, selection.environment)
      | Uploaded_project bundle, Project { selection; _ }, Selection.Project ->
        Ok (Source.Published bundle, selection.environment)
      | ( Host_document _
        , Document { selection = Some selection; _ }
        , Selection.Script (Selected_script _) ) ->
        Ok (Source.Saved, selection.environment)
      | ( Uploaded_project bundle
        , Document { selection = Some selection; _ }
        , Selection.Script (Selected_script _) ) ->
        Ok (Source.Published bundle, selection.environment)
      | _ ->
        conflict
          "The capture has no admitted environment for the chosen Project or script"
    in
    let summary =
      { Summary.host = expected.host
      ; source
      ; basis = expected.basis_fingerprint
      ; environment
      ; target
      ; entrypoint
      }
    in
    Ok { authoring; expected; selection; summary }
;;

let equal t other =
  phys_equal t.authoring other.authoring
  && Context.Expected.equal t.expected other.expected
  && Selection.equal t.selection other.selection
  && Summary.equal t.summary other.summary
;;

let summary t = t.summary

let route t ~authoring ~limits =
  if
    (not (phys_equal t.authoring authoring))
    || not (Agent_client.Authoring.is_current_context authoring t.expected)
  then conflict "The Testing capture is no longer current on this connection"
  else (
    let limits = Developer.Limits.request limits in
    let expected = t.expected in
    match t.selection with
    | Project -> Developer.Route.authoring_project ~limits ~expected
    | Script selector -> Developer.Route.document_script ~limits ~expected ~selector)
;;

let open_checked authoring ~request ~selection ~target ~entrypoint ~verify =
  let open Result.Let_syntax in
  let%bind context = Agent_client.Authoring.open_context authoring request in
  let retained = ref false in
  Exn.protect
    ~finally:(fun () ->
      if not !retained
      then
        Eio.Cancel.protect (fun () ->
          let expected = Context.Expected.of_view context in
          ignore
            (Agent_client.Authoring.close_context
               authoring
               (Context.Close_request.create ~expected)
             : (_, _) result)))
    ~f:(fun () ->
      let%bind () = verify authoring context in
      let%map opened = create ~authoring ~context ~selection ~target ~entrypoint in
      retained := true;
      opened)
;;

let close t =
  Agent_client.Authoring.close_context
    t.authoring
    (Context.Close_request.create ~expected:t.expected)
  |> Result.map ~f:ignore
;;

let read_source t ~connection source_id =
  let open Result.Let_syntax in
  let%bind () =
    if Agent_client.Authoring.is_on_connection t.authoring connection
    then Ok ()
    else
      Error
        (Protocol.Error.create
           Operation_not_found
           ~message:"The captured source has no retained context on this connection"
           ~retryable:false
           ())
  in
  let%bind request =
    Protocol.Authoring.Source_read.Read_request.create ~context:t.expected ~source_id
  in
  match Agent_client.Authoring.read_source t.authoring request with
  | Error { code = Conflict; _ }
    when not (Agent_client.Authoring.is_current_context t.authoring t.expected) ->
    Error
      (Protocol.Error.create
         Lease_stale
         ~message:"The original source context is no longer retained"
         ~retryable:false
         ())
  | result -> result
;;
