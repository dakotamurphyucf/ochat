open! Core
module P = Agent_protocol
module A = P.Authoring
module C = Agent_client
module Runtime = Ochat_desktop_session.Session_runtime
module Backend = Studio_analysis_backend
module Service = Backend.Analysis_service
module Queue = Backend.Analysis_queue
module Scope = Studio_analysis_scope

let get = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let optional condition = if not condition then failwith "Studio analysis proof failed"

let location_probe () =
  let open Backend.Analysis_locations in
  let contents = "(* é 😀 *)\r\nlet item = 1\r\n" in
  let id =
    Chatml_source.Id.create ~package_namespace:"fixture" ~relative_path:"src/a.chatml"
    |> Or_error.ok_exn
  in
  let source =
    A.Source.create
      ~id
      ~digest:(Chatml_source.Digest.of_contents contents ~checkpoint:ignore)
      ~byte_length:(String.length contents)
      ~editor_revision:(Some 7)
    |> get
  in
  let index = create source ~contents |> Option.value_exn in
  let byte_range start_byte end_byte =
    A.Analysis.Byte_range.create ~source ~start_byte ~end_byte |> get
  in
  let native = byte_range 3 11 in
  let projection = function
    | None -> A.Analysis.Site.create ~native ~projection:None |> get
    | Some projection ->
      A.Analysis.Site.create ~native ~projection:(Some projection) |> get
  in
  let project site =
    project
      site
      ~authored:(fun _ -> Some index)
      ~external_read:(fun ~member:_ ~digest:_ -> Some index)
  in
  (match (project (projection (Some (Authored_exact native)))).attribution with
   | Exact { utf16; _ } ->
     let open Chatml_editor_position in
     optional (Int.equal (Position.column (Range.start utf16)) 3);
     optional (Int.equal (Position.column (Range.finish utf16)) 8)
   | _ -> failwith "valid combining and supplementary source lost its exact range");
  let after_emoji = byte_range 11 11 in
  (match (project (projection (Some (Authored_exact after_emoji)))).attribution with
   | Exact { grapheme_column; _ } -> optional (Int.equal grapheme_column 6)
   | _ -> failwith "the authored grapheme column was unavailable");
  let inside_crlf = byte_range 15 15 in
  (match (project (projection (Some (Authored_exact inside_crlf)))).attribution with
   | Exact_unavailable _ -> ()
   | _ -> failwith "a byte inside CRLF acquired an editor location");
  (match (project (projection (Some (Approximate_declaration native)))).attribution with
   | Approximate _ -> ()
   | _ -> failwith "inexact attribution became exact");
  let external_site =
    A.Analysis.Site.create
      ~native
      ~projection:
        (Some
           (External_origin
              { member = "src/a.chatml"
              ; body_digest = A.Source.digest source
              ; start_byte = 3
              ; end_byte = 11
              }))
    |> get
  in
  (match (project external_site).attribution with
   | External { admitted = Some _; _ } -> ()
   | _ -> failwith "independent external source lost provenance");
  match
    (Backend.Analysis_locations.project
       external_site
       ~authored:(fun _ -> Some index)
       ~external_read:(fun ~member:_ ~digest:_ -> None))
      .attribution
  with
  | External { admitted = None; _ } -> ()
  | _ -> failwith "external source reused the declaring editor without an authorized read"
;;

let navigation_probe scope ~path ~baseline =
  let contents = "let main input = Task.pure(`String(Helpers.label))\n" in
  let active = Scope.member ~path ~baseline ~contents ~editor_revision:1 in
  Scope.with_source scope ~current:(fun () -> true) ~active ~related:[] ~f:(fun input ->
    let module Assistance = Service.Assistance in
    let checked = Assistance.check input |> get |> Option.value_exn in
    let byte_offset = String.substr_index_exn contents ~pattern:"label" + 1 in
    let declaration =
      match
        Assistance.navigate
          checked
          ~byte_offset
          ~purpose:Declaration
          ~after:None
          ~max_items:1
        |> get
      with
      | Navigation_page { items = [ declaration ]; _ } -> declaration
      | _ -> failwith "closed Project helper had no checked declaration"
    in
    let destination = Assistance.destination checked declaration |> get in
    let { member; location } = Option.value_exn destination.reveal in
    optional (String.equal member "src/helpers.chatml");
    let source = location.source in
    let foreign =
      let id =
        Chatml_source.Id.create ~package_namespace:"another-project" ~relative_path:member
        |> Or_error.ok_exn
      in
      A.Source.create
        ~id
        ~digest:(A.Source.digest source)
        ~byte_length:(A.Source.byte_length source)
        ~editor_revision:(A.Source.editor_revision source)
      |> get
    in
    let workspace =
      Service.Workspace.project [ source; foreign ] ~source_id:(fun path ->
        Option.some_if (String.equal path member) (A.Source.id source))
    in
    optional
      (Option.equal String.equal
         (Service.Workspace.member workspace (A.Source.id source))
         (Some member));
    optional (Option.is_none (Service.Workspace.member workspace (A.Source.id foreign)));
    let range = Chatml_source.Location.span location.bytes in
    let range =
      A.Analysis.Byte_range.create
        ~source:foreign
        ~start_byte:range.left.offset
        ~end_byte:range.right.offset
      |> get
    in
    let site = A.Analysis.Site.create ~native:range ~projection:None |> get in
    let collision = Assistance.destination checked site |> get in
    optional (Option.is_none collision.reveal);
    Ok ())
  |> get;
  printf
    "Studio navigation resolved a closed Project helper and rejected a foreign ID with \
     identical path and bytes.\n%!"
;;

let completion_probe scope ~path ~baseline =
  let contents = "let seed = 1;; let main input = Helpers.la" in
  let byte_offset = String.length contents in
  let active = Scope.member ~path ~baseline ~contents ~editor_revision:1 in
  Scope.with_source scope ~current:(fun () -> true) ~active ~related:[] ~f:(fun input ->
    let module Assistance = Service.Assistance in
    let source = Assistance.source input in
    let members =
      match Assistance.qualified_members input ~byte_offset ~max_items:8 |> get with
      | Members ([ member ] as members) when String.equal member.name "label" ->
        optional member.provisional;
        optional
          (Option.exists member.display ~f:(fun display ->
             String.equal (Assistance.Query.Display.text display) "string"));
        optional (A.Source.equal (A.Analysis.Byte_range.source member.replace) source);
        optional (Int.equal (A.Analysis.Byte_range.start_byte member.replace) (byte_offset - 2));
        optional (Int.equal (A.Analysis.Byte_range.end_byte member.replace) byte_offset);
        members
      | Members _ | Not_applicable | Unavailable ->
        failwith "first-use Project completion did not use checked configured members"
    in
    (match Studio_assistance_values.members ~source members with
     | Candidates batch ->
       (match Gpuio.Editor_completion.Expert.to_described_wire batch with
        | Some [ { candidate; detail = Some detail } ] ->
          optional (String.equal candidate.label "label");
          optional (String.equal detail "Provisional · string")
        | Some _ | None -> failwith "first-use completion lost its separate detail")
     | Empty | Unavailable -> failwith "checked member became unavailable in the adapter");
    Ok ())
  |> get;
  printf
    "Studio first-use completion retained the checked signature and exact authored edit \
     in the epoch 9 candidate.\n%!"
;;

let external_probe scope ~workspace =
  let path = "attached.chatmd" in
  let read member = Eio.Path.load Eio.Path.(workspace / member) in
  let metadata ~package_namespace ~member contents =
    let id = Chatml_source.Id.create ~package_namespace ~relative_path:member |> Or_error.ok_exn in
    A.Source.create
      ~id
      ~digest:(Chatml_source.Digest.of_contents contents ~checkpoint:ignore)
      ~byte_length:(String.length contents)
      ~editor_revision:None
    |> get
  in
  let contents = read path in
  let baseline = metadata ~package_namespace:"studio-working-copy" ~member:path contents in
  let active = Scope.member ~path ~baseline ~contents ~editor_revision:1 in
  Scope.with_source scope ~current:(fun () -> true) ~active ~related:[] ~f:(fun input ->
    let module Assistance = Service.Assistance in
    let checked = Assistance.check input |> get |> Option.value_exn in
    let package_namespace =
      A.Source.id (Assistance.source input) |> Chatml_source.Id.package_namespace
    in
    let project ~member ~contents =
      let source = metadata ~package_namespace ~member contents in
      let start_byte, end_byte = 4, 8 in
      let native = A.Analysis.Byte_range.create ~source ~start_byte ~end_byte |> get in
      let projection =
        A.Analysis.Site.External_origin
          { member; body_digest = A.Source.digest source; start_byte; end_byte }
      in
      let site = A.Analysis.Site.create ~native ~projection:(Some projection) |> get in
      Assistance.destination checked site |> get
    in
    let member = "src/main.chatml" in
    let accepted = project ~member ~contents:(read member) in
    let target = Option.value_exn accepted.reveal in
    optional (String.equal target.member member);
    let denied = project ~member:"outside.chatml" ~contents:"let confidential = 42\n" in
    optional (Option.is_none denied.reveal);
    Ok ())
  |> get;
  printf "Studio independently read the exact external member and rejected an outside-root path.\n%!"
;;

let verify ~clock ~mono ~workspace runtime connection initialized ~root ~project saved =
  location_probe ();
  let path = "src/main.chatml" in
  let baseline =
    let captured =
      Studio_saved_project.Saved.members saved
      |> List.find_exn ~f:(fun source ->
        String.equal (Chatml_source.Id.relative_path (Chatml_source.id source)) path)
    in
    A.Source.create
      ~id:(Chatml_source.id captured)
      ~digest:(Chatml_source.digest captured)
      ~byte_length:(Chatml_source.byte_length captured)
      ~editor_revision:None
    |> get
  in
  let named_opened = ref false in
  Runtime.with_borrowed
    ~authority:(Runtime.Authority.of_initialized initialized)
    ~connect:(fun () ->
      named_opened := true;
      Ok connection)
    ~f:(fun borrowed ->
      let active =
        Scope.member ~path ~baseline ~contents:"retained local draft" ~editor_revision:1
      in
      match
        Scope.run (Local_document borrowed) ~current:(fun () -> true) ~active ~related:[]
      with
      | Error { code = Permission_denied; _ } -> optional (not !named_opened)
      | _ -> failwith "ordinary local editing opened a named runtime connection");
  let scope =
    Scope.Local_project { runtime; root; saved = (fun () -> Ok saved); project }
  in
  navigation_probe scope ~path ~baseline;
  external_probe scope ~workspace;
  completion_probe scope ~path ~baseline;
  let entered, enter = Eio.Promise.create () in
  let concluded, conclude = Eio.Promise.create () in
  let held_first, release_first = Eio.Promise.create () in
  let held_second, release_second = Eio.Promise.create () in
  let retired, retire = Eio.Promise.create () in
  let delivered, deliver = Eio.Promise.create () in
  let requests = ref [] in
  let answers = ref [] in
  let run revision ~current =
    let contents =
      if revision = 5
      then "(* é 😀 *)\r\nlet main input = Task.pure(`String(Helpers.label))\r\n"
      else "(* é 😀 *)\r\nlet main input = Task.pure(`String(Helpers.missing))\r\n"
    in
    let active = Scope.member ~path ~baseline ~contents ~editor_revision:revision in
    let result = Scope.run scope ~current ~active ~related:[] |> get in
    optional
      (Option.equal Int.equal (A.Source.editor_revision result.source) (Some revision));
    requests := revision :: !requests;
    (match revision, result.evidence with
     | 1, Checked (Failed _, diagnostics) ->
       optional
         (List.exists diagnostics ~f:(fun diagnostic ->
            match diagnostic.primary with
            | Some { attribution = Exact _; _ } -> true
            | _ -> false));
       Eio.Promise.resolve enter ();
       Eio.Promise.await held_first;
       Eio.Promise.resolve retire ()
     | 3, Checked (Failed _, _) ->
       Eio.Promise.resolve conclude ();
       Eio.Promise.await held_second
     | 5, Checked (Complete _, []) -> ()
     | _ -> failwith "service did not analyze the exact admitted overlay");
    result
  in
  Eio.Time.with_timeout_exn clock 20. (fun () ->
    let queue = Queue.create ~clock:mono in
    Eio.Fiber.first
      (fun () ->
         Eio.Switch.run (fun sw ->
           Queue.run queue ~sw ~perform:run ~deliver:(fun revision result ->
             answers := (revision, result) :: !answers;
             Eio.Promise.resolve deliver ())))
      (fun () ->
         let offer revision = Queue.offer queue (Some revision) ~equal:Int.equal in
         offer 1;
         Eio.Promise.await entered;
         offer 2;
         offer 3;
         Eio.Promise.await concluded;
         offer 4;
         offer 5;
         (* Both admitted analysis calls are unrelated to the selected session
           transport. It keeps serving real RPC while their replies are held. *)
         ignore (C.Catalog.resolve_workspace connection ~name:"operations" |> get);
         Eio.Promise.resolve release_second ();
         Eio.Promise.await delivered;
         Eio.Promise.resolve release_first ();
         Eio.Promise.await retired;
         Eio.Fiber.yield ();
         (match !answers with
          | [ (5, _) ] -> ()
          | _ -> failwith "stale result published");
         optional (List.equal Int.equal (List.rev !requests) [ 1; 3; 5 ])));
  printf
    "Studio analysis used 3 real contexts, coalesced 2 edits, dropped stale replies, and \
     isolated local draft bytes.\n\
     %!"
;;
