open! Core
module Profile = Ochat_desktop_hosts.Runtime_profile
module Workspace = Studio_workspace_sources.Workspace_sources
module Copy = Studio_remote_working_copy.Remote_working_copy
module P = Agent_protocol
module A = P.Authoring
module Recovery = Studio_draft_recovery
module Digest = Chatml_source.Digest
module Path = Source.Portable_path

let unavailable =
  P.Error.create
    Permission_denied
    ~message:"The original Studio capture is unavailable."
    ~retryable:false
    ()
;;

let fingerprint profile =
  let open Result.Let_syntax in
  let%bind document = Profile.to_json profile in
  let%map canonical = P.Json_codec.canonical_string document in
  Digest.of_contents canonical ~checkpoint:Eio.Fiber.check
;;

let profile_matches profile (saved : Recovery.named) =
  P.Id.Server.equal (Profile.authority profile).server saved.server
  && Option.exists (Result.ok (fingerprint profile)) ~f:(Digest.equal saved.profile)
;;

let binding client root =
  Agent_client.Authoring.root_recovery_binding (Workspace.authoring client) ~root
;;

let capture profile client capture plan =
  let open Result.Let_syntax in
  let context = Workspace.Capture.context capture in
  let provenance = Copy.provenance plan in
  match A.Context.origin context with
  | Host_project { root; dependency_roots = []; selection; _ } ->
    let%bind profile = fingerprint profile in
    let%bind binding = binding client root in
    let%map root = Result.of_option binding ~error:unavailable in
    ({ profile
     ; server = A.Context.host context
     ; root
     ; project = Copy.Provenance.declaration provenance
     ; selection
     ; inventory = Copy.inventory_fingerprint plan
     }
     : Recovery.named)
  | Host_project _ | Uploaded_project _ | Host_document _ | Supplied_document _ ->
    Error unavailable
;;

let recheck saved client ~members ~current ~authorize =
  let open Result.Let_syntax in
  let check () =
    if not (current ())
    then Error unavailable
    else (
      let%bind () = authorize () in
      if current () then Ok () else Error unavailable)
  in
  let%bind () = check () in
  let%bind roots = Workspace.roots client in
  let%bind eligible =
    List.fold_result roots ~init:[] ~f:(fun matched (root : Workspace.Read.Root.t) ->
      let%bind () = if current () then Ok () else Error unavailable in
      let%map candidate = binding client root.id in
      if Option.exists candidate ~f:(Digest.equal saved.Recovery.root)
      then root :: matched
      else matched)
  in
  match eligible with
  | [ root ] ->
    let%bind project =
      Workspace.read_project client ~root ~member:(Path.to_string saved.project)
    in
    let%bind context =
      Workspace.open_project
        client
        project
        ~dependency_roots:[]
        ~target:saved.selection.target
        ~environment:saved.selection.environment
    in
    Exn.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
          ignore (Workspace.close_capture client context : (unit, P.Error.t) result)))
      ~f:(fun () ->
        let%bind plan = Copy.prepare client context ~still_selected:current ~authorize in
        if not (Digest.equal saved.inventory (Copy.inventory_fingerprint plan))
        then Error unavailable
        else (
          let%bind () =
            List.fold_result members ~init:() ~f:(fun () member ->
              Copy.verify_member plan member)
          in
          let%bind binding = binding client root.id in
          if Option.exists binding ~f:(Digest.equal saved.root)
          then check ()
          else Error unavailable))
  | [] | _ :: _ :: _ -> Error unavailable
;;
