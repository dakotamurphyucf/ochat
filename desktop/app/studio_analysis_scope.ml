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

let context_members members =
  List.map members ~f:(fun source -> A.Source.id source, source)
  |> Map.of_alist_exn (module Bytes.Id)
;;

let workspace_drafts ~source_id ~active ~related _context members =
  let inventory = context_members members in
  let resolve member =
    Option.bind (source_id member.path) ~f:(fun id -> Map.find inventory id)
  in
  let workspace_member id =
    let path = Bytes.Id.relative_path id in
    Option.some_if
      (Map.mem inventory id && Option.exists (source_id path) ~f:(Bytes.Id.equal id))
      path
  in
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
    { Service.active; related; workspace_member }
;;

let source_id ~namespace path =
  Bytes.Id.create ~package_namespace:namespace ~relative_path:path |> Result.ok
;;

let is_chatmd member = String.is_suffix member.path ~suffix:".chatmd"

let document_input member =
  if not (is_chatmd member)
  then Service.Lexical Chatml
  else
    let exception No_script_selection in
    let limits =
      Chatmd_owned_parser.Limits.create
        ~max_input_bytes:(256 * 1024)
        ~max_parse_calls:1
        ~max_tokens:32_768
        ~max_depth:64
      |> Or_error.ok_exn
    in
    let parser =
      Chatmd_owned_parser.create
        limits
        ~on_limit:(fun () -> raise_notrace No_script_selection)
        ~lexer_error_exn:(fun _ -> No_script_selection)
        ~checkpoint:Eio.Fiber.check
    in
    let target =
      try
        let input =
          Chatmd_owned_parser.input
            parser
            ~role:Root
            ~path:member.path
            ~authored:member.contents
            ~effective:member.contents
        in
        let selectors =
          match Chatmd_owned_parser.parse_result parser input with
          | Error _ -> []
          | Ok nodes ->
            List.filter_map nodes ~f:(fun node ->
              match Chatmd_located_ast.node node with
              | Element (Script, attributes, _) -> Some attributes
              | Element _ | Text _ -> None)
        in
        match selectors with
        | [ attributes ] ->
          (match List.filter attributes ~f:(fun (name, _) -> String.equal name "id") with
           | [ (_, Some id) ] -> A.Analysis.Target.selected_script id |> Result.ok
           | _ -> None)
        | _ -> None
      with
      | No_script_selection -> None
    in
    match target with
    | Some target -> Semantic (target, Chatmd_authored)
    | None -> Lexical Chatmd_authored
;;

let document_base context =
  match Context.basis context with
  | Document { source; _ } -> Ok source
  | Project _ -> failure Conflict "The host returned a different document context."
;;

let with_document client ~current ~request ~active ~validate ~f =
  let open Result.Let_syntax in
  let%bind request = request in
  Service.with_source
    client
    ~current
    ~open_context:(fun () ->
      Result.map (Client.open_context client request) ~f:(fun context -> context, ()))
    ~drafts:(fun context () ->
      let%bind base = document_base context in
      let%map () = validate base in
      let workspace_member id =
        Option.some_if (Bytes.Id.equal id (A.Source.id base)) active.path
      in
      { Service.active = to_draft active ~base; related = []; workspace_member })
    ~input:(document_input active)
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

let local_document runtime ~current ~active ~f =
  local runtime ~current (fun client ->
    let request =
      Context.Open_request.create_supplied_document
        ~member:active.path
        ~default_environment:None
        ~contents:active.contents
    in
    with_document client ~current ~request ~active ~validate:(fun _ -> Ok ()) ~f)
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

let host_document client ~root ~environment ~current ~active ~f =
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
    ~validate:(fun base ->
      if same_bytes base active.baseline
      then Ok ()
      else failure Conflict "The selected host member differs from the editor backing.")
    ~f
;;

let local_project_document runtime ~root ~saved ~environment ~current ~active ~f =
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
    host_document client ~root:root.id ~environment ~current ~active ~f)
;;

let host selection ~current ~active ~related ~f =
  let open Result.Let_syntax in
  let%bind () = check current in
  let%bind () = Runtime.verify selection.runtime in
  let%bind () = check current in
  let client = Sources.authoring selection.sources in
  match selection.project with
  | None ->
    host_document client ~root:selection.root.id ~environment:None ~current ~active ~f
  | Some (_, _, environment) when is_chatmd active ->
    host_document client ~root:selection.root.id ~environment ~current ~active ~f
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

let with_source scope ~current ~active ~related ~f =
  match scope with
  | Local_document runtime -> local_document runtime ~current ~active ~f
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
        ~f
    else local_project runtime ~root ~saved ~current ~active ~related ~f
  | Host selected ->
    let open Result.Let_syntax in
    let%bind result = host selected ~current ~active ~related ~f in
    let%bind () = Runtime.verify selected.runtime in
    let%map () = check current in
    result
;;

let run scope ~current ~active ~related =
  with_source scope ~current ~active ~related ~f:Service.analyze
;;
