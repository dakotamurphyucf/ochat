open! Core
module P = Agent_protocol
module S = Agent_server
module Project_access = S.Authoring_project_access_configuration
module Upload_access = S.Authoring_upload_access_configuration

let declaration =
  {|{"schema_version":1,"namespace":"studio-publication","source_dirs":["src"],"dependencies":{"dep":{"source":{"kind":"local","path":"packages/utility"},"project":"utility.project.json"}},"default_environment":"default","environments":{"default":{"modules":{"Imported":"dep.Util"}}},"entries":{"main":{"source":"src/main.chatml","target":"one_off_v1"}}}|}
;;

let dependency =
  {|{"schema_version":1,"namespace":"studio-utility","source_dirs":["src"],"default_environment":"default","environments":{"default":{"modules":{}}}}|}
;;

let prepare env root =
  let project_root = Filename.concat root "project" in
  let project = Eio.Path.(Eio.Stdenv.fs env / project_root) in
  let save relative text =
    let file = Eio.Path.(project / relative) in
    let directory, _ = Eio.Path.split file |> Option.value_exn in
    Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 directory;
    if not (Eio.Path.is_file file) then Eio.Path.save ~create:(`Exclusive 0o600) file text
  in
  save "publication.project.json" declaration;
  save "src/main.chatml" "let main input = Task.pure(`String(Imported.value))\n";
  save "packages/utility/utility.project.json" dependency;
  save "packages/utility/src/util.chatml" "let value = \"Original utility\"\n";
  project_root
;;

let configure ~project_root ~rebind (config : S.Config.t) =
  let principal_id =
    match P.Id.Principal.of_string "pri_named_fixture" with
    | Ok id -> id
    | Error error -> raise_s [%sexp (error : P.Error.t)]
  in
  let authentication_kind = "synthetic.bearer" in
  let request = Project_access.Selection.Entry { name = "main"; environment = None } in
  let project_sources =
    { S.Project_source_configuration.local_only with external_roots = [ project_root ] }
  in
  let authoring_project_access : Project_access.t =
    { read_grants = [ { root = project_root; principal_id; authentication_kind } ]
    ; selections =
        [ { root = project_root
          ; project = "publication.project.json"
          ; request
          ; target = One_off_v1
          }
        ]
    }
  in
  let upload_access : Upload_access.t =
    { mode = Augment_core
    ; grants =
        ([ Upload_access.Grant.Upload_write; Publish; Bundle_read ]
         @ if rebind then [ Rebind ] else [])
        |> List.map ~f:(fun operation ->
          { Upload_access.Grant.principal_id; authentication_kind; operation })
    ; selections =
        [ { principal_id
          ; authentication_kind
          ; request
          ; selected_environment = "default"
          ; target = One_off_v1
          }
        ]
    }
  in
  let developer : S.Developer_startup_configuration.t =
    let module Dev = S.Developer_startup_configuration in
    let uploaded =
      Dev.Source.Authoring_project (Uploaded_project { environment = "default" })
    in
    { selections =
        [ { source = uploaded
          ; target = One_off_v1
          ; principals = [ { principal_id; authentication_kind } ]
          }
        ]
    ; capacity = Dev.Capacity.standard_v1
    ; model = Disabled
    ; approvals = Disabled
    ; repl = Disabled
    ; portable = true
    ; traces = Trace_full
    }
  in
  { config with
    server =
      { config.server with
        project_sources = Some project_sources
      ; authoring_project_access = Some authoring_project_access
      ; authoring_upload_access = Some upload_access
      ; developer = Some developer
      }
  }
;;
