open! Core
module P = Agent_protocol
module A = P.Authoring
module Context = A.Context
module Runtime = Ochat_desktop_session.Session_runtime
module Sources = Studio_workspace_sources.Workspace_sources
module Saved = Studio_workspace_files.Workspace_saved_capture
module Client = Agent_client.Authoring
module Service = Studio_analysis_backend.Analysis_service
module Bytes = Chatml_source
module Scripts = Studio_document_scripts

type member =
  { path : string
  ; baseline : A.Source.t
  ; contents : string
  ; editor_revision : int
  }

let member ~path ~baseline ~contents ~editor_revision =
  { path; baseline; contents; editor_revision }
;;

type host_selection =
  { runtime : Runtime.t
  ; sources : Sources.t
  ; root : Sources.Read.Root.t
  ; project : (Sources.Project.t * Context.Selection.target * string option) option
  }

type t =
  | Local_document of Runtime.t
  | Local_project of
      { runtime : Runtime.t
      ; root : Sources.Read.Root.t
      ; project : Studio_local_workspace.project
      ; saved : unit -> (Saved.t, string) result
      }
  | Host of host_selection

let failure code message = Error (P.Error.create code ~message ~retryable:false ())
let revoked () = failure Interrupted "The selected source or runtime changed."
let check current = if current () then Ok () else revoked ()

let same_bytes a b =
  Bytes.Digest.equal (A.Source.digest a) (A.Source.digest b)
  && Int.equal (A.Source.byte_length a) (A.Source.byte_length b)
;;

let to_draft member ~base =
  Service.Draft.create
    ~base
    ~editor:member.baseline
    ~contents:member.contents
    ~editor_revision:member.editor_revision
;;

let workspace_drafts ~source_id ~active ~related _context members =
  let workspace = Service.Workspace.project members ~source_id in
  let resolve member = Service.Workspace.source workspace ~member:member.path in
  let bind member base =
    if same_bytes member.baseline base
    then Ok (to_draft member ~base)
    else failure Conflict "A captured Project member differs from the editor backing."
  in
  let open Result.Let_syntax in
  match resolve active with
  | None ->
    failure Workspace_unavailable "The selected file is outside this analysis Project."
  | Some base ->
    let%bind active = bind active base in
    let%map related =
      List.fold_result related ~init:[] ~f:(fun found member ->
        match resolve member with
        | None -> Ok found
        | Some base ->
          let%map draft = bind member base in
          draft :: found)
    in
    { Service.active; related; workspace }
;;

let source_id ~namespace path =
  Bytes.Id.create ~package_namespace:namespace ~relative_path:path |> Result.ok
;;

let is_chatmd member = String.is_suffix member.path ~suffix:".chatmd"

let document_input member selection =
  let open Result.Let_syntax in
  let inventory () = Scripts.parse ~path:member.path ~contents:member.contents in
  if not (is_chatmd member)
  then Ok (Service.Lexical Chatml, None)
  else (
    let%map selected =
      match selection with
      | None -> Ok (Result.ok (inventory ()) |> Option.bind ~f:Scripts.sole_declaration)
      | Some selection ->
        Result.bind (inventory ()) ~f:(fun inventory ->
          Scripts.select inventory selection)
        |> Result.map ~f:Option.some
        |> Result.map_error ~f:Scripts.unavailable_error
    in
    match selected with
    | Some declaration ->
      ( Service.Semantic (Scripts.target declaration, Chatmd_authored)
      , Some (Scripts.admits declaration) )
    | None -> Service.Lexical Chatmd_authored, None)
;;

let document_base context =
  match Context.basis context with
  | Document { source; _ } -> Ok source
  | Project _ -> failure Conflict "The host returned a different document context."
;;

let with_document client ~current ~request ~active ~script ~validate ~f =
  let open Result.Let_syntax in
  let%bind request = request in
  let%bind input, admit_script = document_input active script in
  Service.with_source
    ?admit_script
    client
    ~current
    ~open_context:(fun () ->
      Result.map (Client.open_context client request) ~f:(fun context -> context, ()))
    ~drafts:(fun context () ->
      let%bind base = document_base context in
      let%map () = validate base in
      let workspace = Service.Workspace.document base ~member:active.path in
      { Service.active = to_draft active ~base; related = []; workspace })
    ~input
    ~f
;;

let local runtime ~current f =
  let open Result.Let_syntax in
  let%bind () = check current in
  let%bind connection, _ =
    Runtime.connect_local_analysis runtime
    |> Result.map_error ~f:(function Unavailable error | Authority_changed error -> error)
  in
  Exn.protect
    ~finally:(fun () ->
      Eio.Cancel.protect (fun () -> Agent_client.Connection.close connection))
    ~f:(fun () ->
      let%bind client = Client.create connection in
      let%bind () = check current in
      f client)
;;

let local_document runtime ~current ~active ~script ~f =
  match script with
  | Some (Scripts.External_at _ | External_named _) ->
    failure
      Workspace_unavailable
      "Open this ChatMD from an authorized Project to open its external script."
  | Some (At_caret _ | Named _) | None ->
    local runtime ~current (fun client ->
      let request =
        Context.Open_request.create_supplied_document
          ~member:active.path
          ~default_environment:None
          ~contents:active.contents
      in
      with_document client ~current ~request ~active ~script ~validate:(fun _ -> Ok ()) ~f)
;;

let observe_saved saved =
  saved ()
  |> Result.map_error ~f:(fun message ->
    P.Error.create Conflict ~message ~retryable:false ())
;;

let registered_root client ~(root : Sources.Read.Root.t) ~current =
  let open Result.Let_syntax in
  let%bind roots = Client.roots client in
  let%bind () = check current in
  match
    List.filter roots.roots ~f:(fun candidate ->
      String.equal candidate.display_name root.display_name)
  with
  | [ root ] -> Ok root
  | _ -> failure Workspace_unavailable "This Mac no longer offers the selected root."
;;

let local_project runtime ~root ~saved ~current ~active ~related ~f =
  let open Result.Let_syntax in
  let%bind saved = observe_saved saved in
  let source_id path =
    let members = Saved.members saved in
    match
      List.filter members ~f:(fun source ->
        String.equal path (Bytes.Id.relative_path (Bytes.id source)))
    with
    | [ source ] -> Some (Bytes.id source)
    | _ -> None
  in
  local runtime ~current (fun client ->
    let open_context () =
      let%bind root = registered_root client ~root ~current in
      (* Match the complete selected inventory before sending any drafts. *)
      Studio_saved_project.open_for_analysis client ~root saved
    in
    Service.with_source
      client
      ~current
      ~open_context
      ~drafts:(workspace_drafts ~source_id ~active ~related)
      ~input:(Semantic (A.Analysis.Target.project, Chatml))
      ~f)
;;

let host_document client ~root ~environment ~current ~active ~script ~f =
  let request =
    Context.Open_request.create_host_document
      ~root
      ~member:active.path
      ~default_environment:environment
  in
  with_document
    client
    ~current
    ~request
    ~active
    ~script
    ~validate:(fun base ->
      if same_bytes base active.baseline
      then Ok ()
      else failure Conflict "The selected host member differs from the editor backing.")
    ~f
;;

let local_project_document runtime ~root ~saved ~environment ~current ~active ~script ~f =
  let open Result.Let_syntax in
  let%bind saved = observe_saved saved in
  local runtime ~current (fun client ->
    let%bind root = registered_root client ~root ~current in
    let%bind context, _ = Studio_saved_project.open_for_analysis client ~root saved in
    let%bind _ =
      Eio.Cancel.protect (fun () ->
        let expected = Context.Expected.of_view context in
        Client.close_context client (Context.Close_request.create ~expected))
    in
    let%bind () = check current in
    host_document client ~root:root.id ~environment ~current ~active ~script ~f)
;;

let host selection ~current ~active ~related ~script ~f =
  let open Result.Let_syntax in
  let%bind () = check current in
  let%bind () = Runtime.verify selection.runtime in
  let%bind () = check current in
  let client = Sources.authoring selection.sources in
  match selection.project with
  | None ->
    host_document
      client
      ~root:selection.root.id
      ~environment:None
      ~current
      ~active
      ~script
      ~f
  | Some (_, _, environment) when is_chatmd active ->
    host_document client ~root:selection.root.id ~environment ~current ~active ~script ~f
  | Some (project, target, environment) ->
    let open_context () =
      let%map capture =
        Sources.open_project
          selection.sources
          project
          ~dependency_roots:[]
          ~target
          ~environment
      in
      Sources.Capture.context capture, Sources.Capture.sources capture
    in
    let namespace = Sources.Project.name project in
    Service.with_source
      client
      ~current
      ~open_context
      ~drafts:(workspace_drafts ~source_id:(source_id ~namespace) ~active ~related)
      ~input:(Semantic (A.Analysis.Target.project, Chatml))
      ~f
;;

let same_root (a : Sources.Read.Root.t) (b : Sources.Read.Root.t) =
  P.Id.Authoring_root.equal a.id b.id
;;

let same_project (a, target_a, env_a) (b, target_b, env_b) =
  phys_equal a b
  && Context.Selection.equal_target target_a target_b
  && Option.equal String.equal env_a env_b
;;

let equal a b =
  match a, b with
  | Local_document a, Local_document b -> phys_equal a b
  | Local_project a, Local_project b ->
    phys_equal a.runtime b.runtime
    && same_root a.root b.root
    && phys_equal a.project b.project
  | Host a, Host b ->
    phys_equal a.runtime b.runtime
    && phys_equal a.sources b.sources
    && same_root a.root b.root
    && Option.equal same_project a.project b.project
  | _ -> false
;;

let host_id = function
  | Local_document runtime | Local_project { runtime; _ } | Host { runtime; _ } ->
    Runtime.Authority.server_id (Runtime.authority runtime)
;;

let with_source ?script scope ~current ~active ~related ~f =
  match scope with
  | Local_document runtime -> local_document runtime ~current ~active ~script ~f
  | Local_project { runtime; root; project; saved } ->
    if is_chatmd active
    then
      local_project_document
        runtime
        ~root
        ~saved
        ~environment:project.environment
        ~current
        ~active
        ~script
        ~f
    else local_project runtime ~root ~saved ~current ~active ~related ~f
  | Host selected ->
    let open Result.Let_syntax in
    let%bind result = host selected ~current ~active ~related ~script ~f in
    let%bind () = Runtime.verify selected.runtime in
    let%map () = check current in
    result
;;

let run scope ~current ~active ~related =
  with_source scope ~current ~active ~related ~f:Service.analyze
;;
