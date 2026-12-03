open! Core
module P = Agent_protocol
module A = Agent_session
module Actor = A.Session_actor
module W = P.Recovery_note_read
module Catalog = Recovery_notes.Catalog

let denied () =
  P.Error.create
    Permission_denied
    ~message:"owned recovery notes are unavailable"
    ~retryable:false
    ()
;;

let stale () =
  P.Error.create
    Conflict
    ~message:"owned recovery note selection changed"
    ~retryable:false
    ()
;;

let metadata (row : Catalog.metadata) =
  let%bind.Result selection =
    W.Share.Selection.create
      ~id:(Catalog.Note_id.to_int64 row.selection.id)
      ~revision:(Catalog.Note_revision.to_int64 row.selection.revision)
  in
  W.Metadata.create selection ~path:row.path ~byte_length:row.byte_length
;;

let dispatch factory ~context ~actor ~registry ~server_id ~on_release request =
  let open Result.Let_syntax in
  let subject = W.Request.source request in
  let session = subject.session in
  let%bind { Recovery_note_operator_selection.factory; entry; access; _ } =
    Recovery_note_operator_selection.admit
      factory
      ~context
      ~actor
      ~registry
      ~server_id
      ~feature:W.feature
      ~not_negotiated:"owned recovery notes were not negotiated"
      ~unavailable:denied
      ~scopes:[ View_session_transcript ]
      subject
  in
  let check_owner () =
    let%bind () = Session_factory.check_registered_owner factory entry ~session in
    Session_registry.check_native_metadata_publication registry entry
  in
  let%bind () = check_owner () in
  let%bind observation = Actor.observe_resource_state entry.actor in
  let check effect_kind validate =
    let%bind () = check_owner () in
    let%bind state = Actor.Resource_observation.check_recovery_current observation in
    let%bind _ =
      A.Recovery_note_access.check_now access state ~owner:session ~effect_kind
    in
    let%bind catalog =
      A.Recovery_note_session.for_owner state.recovery_notes ~owner:session
    in
    validate catalog
  in
  let%bind response, release =
    match request with
    | W.Request.List _ ->
      let%bind revision, rows = Actor.list_recovery_notes entry.actor ~access in
      let%bind rows = Result.all (List.map rows ~f:metadata) in
      let%map response =
        W.Response.listed
          ~catalog_revision:(Catalog.Catalog_revision.to_int64 revision)
          rows
      in
      ( response
      , fun () ->
          check List (fun catalog ->
            if Catalog.Catalog_revision.equal revision (Catalog.revision catalog)
            then Ok ()
            else Error (stale ())) )
    | Read (_, selected) ->
      let%bind id = Catalog.Note_id.of_int64 selected.id in
      let%bind revision = Catalog.Note_revision.of_int64 selected.revision in
      let selection = { Catalog.id; revision } in
      let%bind content = Actor.read_recovery_note entry.actor ~access selection in
      let%map response =
        W.Response.contents selected (Catalog.Content.to_string content)
      in
      ( response
      , fun () ->
          check Read (fun catalog ->
            Catalog.read catalog selection
            |> Result.map ~f:ignore
            |> Result.map_error ~f:(fun _ -> stale ())) )
  in
  let%map () = release () in
  on_release release;
  response
;;
