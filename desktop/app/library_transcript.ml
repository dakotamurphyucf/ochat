open! Core
module P = Agent_protocol
module Authority = Library_service.Scope
module Rendering = History_chatmd.Rendering
module Picker = Gpuio_eio.File_dialog

let problem code message = P.Error.create code ~message ~retryable:false ()

let choose window =
  let config =
    let open Or_error.Let_syntax in
    let%bind directory =
      Gpuio.File_path.of_string (Option.value (Sys.getenv "HOME") ~default:"/")
    in
    Picker.Save.create
      ~directory
      ~suggested_name:"session.chatmd"
      ~title:"Export transcript"
      ~accept_label:"Export"
      ()
  in
  match config with
  | Error _ ->
    Bonsai.Effect.return
      (Error (problem Invalid_request "The export destination is unavailable."))
  | Ok config ->
    Bonsai.Effect.map
      (Picker.save window ~config)
      ~f:
        (Result.map_error ~f:(fun _ ->
           problem Invalid_state "The Save dialog could not be opened."))
;;

let render snapshot =
  let options =
    Rendering.Limits.create
      ~max_bytes:(64 * 1024 * 1024)
      ~max_work_steps:(256 * 1024 * 1024)
      ~json_limits:Document_schema.Limits.default
  in
  Result.bind options ~f:(fun limits ->
    Agent_session.Chatmd_export.render_public_bounded
      (P.Public.Snapshot.fields snapshot).canonical_history.entries
      ~limits
      ~checkpoint:Eio.Fiber.check)
  |> Result.map_error ~f:(fun _ ->
    problem Resource_limit "This transcript exceeds the export limits.")
;;

let save authority ~env ~row ~destination =
  let open Result.Let_syntax in
  let%bind expected =
    P.Session_catalog.lifecycle_expected row ~server_id:(Authority.server_id authority)
  in
  let%bind snapshot =
    Authority.read authority (fun connection ->
      Agent_client.Canonical_export.read_retained_view
        connection
        ~expected
        ~limits:Document_schema.Limits.default
        ~checkpoint:Eio.Fiber.check)
  in
  let%bind text = render snapshot in
  let%bind () = Authority.check authority in
  let path = Eio.Path.(Eio.Stdenv.fs env / Gpuio.File_path.to_string destination) in
  let denied = ref None in
  let publish ~temporary ~path =
    (* The native chooser supplies an absolute OS path. Keep rename synchronous
       inside the exact approval lease; yielding would split validation and publication. *)
    match
      Authority.publish authority (fun () ->
        Stdlib.Sys.rename (Eio.Path.native_exn temporary) (Eio.Path.native_exn path))
    with
    | Ok () -> Ok ()
    | Error error ->
      denied := Some error;
      Or_error.error_string "The original session selection changed."
  in
  Agent_client.Blob_download.install_atomic_guarded
    ~path
    ~publish
    ~download:(fun output ->
      Eio.Flow.copy_string text output;
      Ok ())
  |> Result.map_error ~f:(fun _ ->
    Option.value
      !denied
      ~default:
        (problem Invalid_state "The transcript could not be saved to the selected file."))
;;
