open! Core
module P = Agent_protocol
module S = Agent_server
module Project_access = S.Authoring_project_access_configuration
module Upload_access = S.Authoring_upload_access_configuration

let authoring_token = "fixture-daemon-authoring"
let authoring_session = "Review the authoring fixture"
let authoring_document = "authoring.chatmd"

let authoring_prompt =
  "<developer>Use only the isolated authoring acceptance sources.</developer>\n"
;;

let document =
  {|<developer>é 😀 use the captured authoring sources.</developer>
<script id="embedded" language="chatml" kind="tool" project="publication.project.json"
        environment="embedded-review">
let decode value = value
let main input = Task.pure(`String(decode(Embedded.value)))
</script>
<script id="external" language="chatml" kind="tool" src="external-authoring.chatml"
        project="publication.project.json" environment="external-review"/>
|}
;;

let external_document =
  "(* é 😀 *)\r\n\
   let decode value = value\r\n\
   let main input = Task.pure(`String(decode(External.value)))\r\n"
;;

let declaration =
  {|{"schema_version":1,"namespace":"studio-publication","source_dirs":["src"],"dependencies":{"dep":{"source":{"kind":"local","path":"packages/utility"},"project":"utility.project.json"}},"default_environment":"default","environments":{"default":{"modules":{"Imported":"dep.Util"}}},"entries":{"main":{"source":"src/main.chatml","target":"one_off_v1"}}}|}
;;

let dependency =
  {|{"schema_version":1,"namespace":"studio-utility","source_dirs":["src"],"default_environment":"default","environments":{"default":{"modules":{}}}}|}
;;

let authoring_declaration =
  String.substr_replace_first
    declaration
    ~pattern:{|"default":{"modules":{"Imported":"dep.Util"}}|}
    ~with_:
      {|"default":{"modules":{"Imported":"dep.Util"}},"embedded-review":{"modules":{"Embedded":"dep.Util"}},"external-review":{"modules":{"External":"dep.Util"}}|}
;;

let prepare ?(authoring = false) env root =
  let project_root = Filename.concat root "project" in
  let project = Eio.Path.(Eio.Stdenv.fs env / project_root) in
  let save relative text =
    let file = Eio.Path.(project / relative) in
    let directory, _ = Eio.Path.split file |> Option.value_exn in
    Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 directory;
    if not (Eio.Path.is_file file) then Eio.Path.save ~create:(`Exclusive 0o600) file text
  in
  save
    "publication.project.json"
    (if authoring then authoring_declaration else declaration);
  if authoring then save "external-authoring.chatml" external_document;
  save "src/main.chatml" "let main input = Task.pure(`String(Imported.value))\n";
  save "packages/utility/utility.project.json" dependency;
  save "packages/utility/src/util.chatml" "let value = \"Original utility\"\n";
  project_root
;;

let prepare_authoring env root =
  let project_root = prepare ~authoring:true env root in
  let path = Eio.Path.(Eio.Stdenv.fs env / project_root / authoring_document) in
  if not (Eio.Path.is_file path)
  then
    Eio.Path.save
      ~create:(`Exclusive 0o600)
      path
      (String.substr_replace_all document ~pattern:"\n" ~with_:"\r\n");
  project_root
;;

let configure
      ?(joined_authoring = false)
      ?(upload = true)
      ~project_root
      ~rebind
      (config : S.Config.t)
  =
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
  let project_selection request : Project_access.Selection.t =
    { root = project_root
    ; project = "publication.project.json"
    ; request
    ; target = One_off_v1
    }
  in
  let authoring_project_access : Project_access.t =
    let scripts =
      if joined_authoring
      then
        List.map [ "embedded-review"; "external-review" ] ~f:(fun environment ->
          project_selection (Library { environment = Some environment }))
      else []
    in
    { read_grants = [ { root = project_root; principal_id; authentication_kind } ]
    ; selections = project_selection request :: scripts
    }
  in
  let operations =
    let open Upload_access.Grant in
    (if upload then [ Upload_write; Publish ] else [])
    @ [ Bundle_read ]
    @ if rebind then [ Rebind ] else []
  in
  let upload_access : Upload_access.t =
    { mode = Augment_core
    ; grants =
        operations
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
    let source_selection source : Dev.Selection.t =
      { source
      ; target = One_off_v1
      ; principals = [ { principal_id; authentication_kind } ]
      }
    in
    let selections =
      source_selection uploaded
      ::
      (if joined_authoring
       then
         [ source_selection
             (Authoring_project
                (Host_project
                   { root = project_root; project = "publication.project.json"; request }))
         ]
       else [])
    in
    { selections
    ; capacity = Dev.Capacity.standard_v1
    ; model = Disabled
    ; approvals = Disabled
    ; repl = (if joined_authoring then Standard_v1 else Disabled)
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
