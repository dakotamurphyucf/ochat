open! Core
module P = Agent_protocol
module A = P.Authoring
module Read = A.Source_read
module Client = Agent_client.Authoring
module Path = Source.Portable_path

type t = Client.t

let create = Client.create
let authoring t = t

let roots t =
  let%map.Result result = Client.roots t in
  result.roots
;;

let list_members t ~(root : Read.Root.t) ~directory =
  let open Result.Let_syntax in
  let%bind request = Read.Host_list_request.create ~root:root.id ~directory in
  let%map result = Client.list_host_members t request in
  result.members
;;

module Source = struct
  type t =
    { metadata : A.Source.t
    ; contents : string
    }

  let metadata t = t.metadata
  let contents t = t.contents
end

let read_member t ~(root : Read.Root.t) ~member =
  let open Result.Let_syntax in
  let%bind request = Read.Host_read_request.create ~root:root.id ~member in
  let%map response = Client.read_host_member t request in
  { Source.metadata = Read.Host_read_result.source response
  ; contents = Read.Host_read_result.contents response
  }
;;

module Project = struct
  type t =
    { root : Read.Root.t
    ; member : string
    ; digest : Chatml_source.Digest.t
    ; declaration : Chatml_project.t
    ; environments : string list
    }

  let name t = Chatml_project.namespace t.declaration
  let member t = t.member

  let entries t =
    Chatml_project.entries t.declaration |> List.map ~f:Chatml_project.Entry.name
  ;;

  let environments t = t.environments

  let entry_source t ~entry:name =
    Chatml_project.entries t.declaration
    |> List.find ~f:(fun entry -> String.equal (Chatml_project.Entry.name entry) name)
    |> Option.map ~f:(fun entry -> Chatml_project.Entry.source entry |> Path.to_string)
  ;;
end

let read_project t ~root ~member =
  let open Result.Let_syntax in
  let invalid =
    P.Error.invalid_request "This source is not a valid Project declaration."
  in
  let%bind contents = read_member t ~root ~member in
  let source = Source.metadata contents in
  let checkpoint () = Eio.Fiber.check () in
  let%bind source =
    Chatml_source.create
      (A.Source.id source)
      ~contents:(Source.contents contents)
      ~expected_digest:(Some (A.Source.digest source))
      ~max_bytes:(Some (Client.capabilities t).limits.max_source_bytes)
      ~checkpoint
    |> Result.map_error ~f:(fun _ -> invalid)
  in
  let%bind declaration =
    Chatml_project.decode source ~limits:Document_schema.Limits.default ~checkpoint
    |> Result.map_error ~f:(fun _ -> invalid)
  in
  let limit =
    P.Error.create
      Resource_limit
      ~message:"This Project has too many entry or environment choices."
      ~retryable:false
      ()
  in
  let%bind () =
    if List.length (Chatml_project.entries declaration) <= 64 then Ok () else Error limit
  in
  let%map environments =
    Chatml_project.Environment_names.list declaration ~max_names:64 ~checkpoint
    |> Result.map_error ~f:(fun _ -> limit)
  in
  { Project.root
  ; member
  ; digest = Chatml_source.digest source
  ; declaration
  ; environments
  }
;;

module Capture = struct
  type t =
    { context : A.Context.t
    ; sources : A.Source.t list
    }

  let context t = t.context
  let sources t = t.sources

  let matches_selection t ~target ~environment =
    match A.Context.origin t.context with
    | Host_project { selection; _ } ->
      A.Context.Selection.equal_target selection.target target
      && Option.equal String.equal selection.environment environment
    | Uploaded_project _ | Host_document _ | Supplied_document _ -> false
  ;;
end

let close t context =
  let expected = A.Context.Expected.of_view context in
  Client.close_context t (A.Context.Close_request.create ~expected)
  |> Result.map ~f:ignore
;;

let open_project t (project : Project.t) ~dependency_roots ~target ~environment =
  let open Result.Let_syntax in
  let verify_declaration () =
    let%bind contents = read_member t ~root:project.root ~member:project.member in
    if
      Chatml_source.Digest.equal
        project.digest
        (A.Source.digest (Source.metadata contents))
    then Ok ()
    else
      Error
        (P.Error.create
           Conflict
           ~message:"The Project declaration changed."
           ~retryable:false
           ())
  in
  let%bind () = verify_declaration () in
  let%bind selection = A.Context.Selection.create ~target ~environment in
  let%bind request =
    A.Context.Open_request.create_host_project
      ~root:project.root.id
      ~dependency_roots:(List.map dependency_roots ~f:(fun root -> root.Read.Root.id))
      ~project_member:project.member
      ~selection
  in
  let%bind context = Client.open_context t request in
  let captured = ref false in
  Exn.protect
    ~finally:(fun () ->
      if not !captured
      then
        Eio.Cancel.protect (fun () -> ignore (close t context : (unit, P.Error.t) result)))
    ~f:(fun () ->
      let%bind () = verify_declaration () in
      let%bind request =
        Read.List_request.create
          ~context:(A.Context.Expected.of_view context)
          ~package_namespace:None
          ~directory:None
      in
      let%bind listed = Client.list_sources t request in
      if Read.List_result.truncated listed
      then
        Error
          (P.Error.create
             Resource_limit
             ~message:
               "This Project exceeds the available source inventory. Open a member \
                directly."
             ~retryable:false
             ())
      else (
        captured := true;
        Ok { Capture.context; sources = Read.List_result.sources listed }))
;;

let read_source t (capture : Capture.t) source_id =
  let open Result.Let_syntax in
  let%bind request =
    Read.Read_request.create
      ~context:(A.Context.Expected.of_view capture.context)
      ~source_id
  in
  let%map answer = Client.read_source t request in
  { Source.metadata = Read.Read_result.source answer
  ; contents = Read.Read_result.contents answer
  }
;;

let close_capture t (capture : Capture.t) = close t capture.context
