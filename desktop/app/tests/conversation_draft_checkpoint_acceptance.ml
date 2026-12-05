open! Core
module P = Agent_protocol
module Input = Gpuio.Text_input
module Drafts = Desktop_drafts
module Entry = Drafts.Entry
module Draft = Desktop_conversation_draft
module Store = Desktop_draft_checkpoint
module Session = Desktop_route_checkpoint.Session
module Profile = Ochat_desktop_hosts.Runtime_profile

let ok = function
  | Ok value -> value
  | Error _ -> failwith "unexpected Conversation draft fixture result"
;;

let selection ~anchor ~head = Input.Selection.create ~anchor ~head |> Or_error.ok_exn
let text = " \nα🧪tail \n"
let directed = selection ~anchor:8 ~head:2

let bookmark =
  { P.History.Window_request.id = P.History.Id.of_string "4:test:7" |> ok
  ; content_revision = P.History.Content_revision.of_int64 2L |> ok
  ; generation = 4
  }
;;

let payload () =
  let trailing = { bookmark with id = P.History.Id.of_string "4:test:8" |> ok } in
  let saved = Draft.Bookmark.create ~trailing bookmark ~offset:29.25 in
  let expected = Draft.Payload.create ~text ~selection:directed ~bookmark:saved |> ok in
  let bytes = Draft.Payload.encode expected |> ok in
  let actual = Draft.Payload.decode bytes |> ok in
  assert (String.equal text (Draft.Payload.text actual));
  assert (Input.Selection.equal directed (Draft.Payload.selection actual));
  let restored = Draft.Payload.bookmark actual |> Option.value_exn in
  let anchor = Draft.Bookmark.anchor restored in
  assert (P.History.Id.equal bookmark.id anchor.id);
  assert (
    P.History.Content_revision.equal bookmark.content_revision anchor.content_revision);
  assert (Int.equal bookmark.generation anchor.generation);
  assert (Float.equal 29.25 (Draft.Bookmark.offset restored));
  assert (
    Option.exists restored.trailing ~f:(fun after ->
      P.History.Id.equal trailing.id after.id));
  assert (Option.is_none (Draft.Bookmark.create ~trailing:bookmark bookmark ~offset:29.25));
  let split = selection ~anchor:6 ~head:2 in
  assert (Result.is_error (Draft.Payload.create ~text ~selection:split ~bookmark:None));
  assert (Result.is_error (Draft.Payload.decode (bytes ^ "\000")));
  let maximum = 256 * 1024 in
  let controls = String.make maximum '\027' in
  let selection = selection ~anchor:maximum ~head:0 in
  let large = Draft.Payload.create ~text:controls ~selection ~bookmark:None |> ok in
  let encoded = Draft.Payload.encode large |> ok in
  assert (String.length encoded < 1024 * 1024);
  assert (String.equal controls (Draft.Payload.text (Draft.Payload.decode encoded |> ok)))
;;

let admit drafts ~key ~reference ~principal ~origin ~current ~check ~unsent =
  let entry =
    Drafts.open_entry drafts ~origin ~principal ~reference ~on_change:ignore
    |> Option.value_exn
  in
  let authority : Entry.authority = { key; current; check; unsent } in
  Entry.bind entry authority;
  entry, authority
;;

let snapshot ?(text = text) revision selection =
  let window =
    Gpuio_protocol.Window_id.create ~slot:1L ~generation:1L |> Or_error.ok_exn
  in
  let node = Gpuio_protocol.Node_id.create ~slot:1L ~generation:1L |> Or_error.ok_exn in
  let revision = Input.Revision.of_int64 revision |> Or_error.ok_exn in
  Input.Expert.snapshot
    ~window
    ~node
    ~revision
    ~text
    ~selection
    ~composition:None
    ~focused:true
  |> Or_error.ok_exn
;;

let run env home =
  let store () = Store.create ~env ~home:(Some home) in
  let server = P.Id.Server.of_string "srv_draft_fixture" |> ok in
  let session id =
    let session_id = P.Id.Session.of_string id |> ok in
    P.Session_ref.create ~server_id:server ~session_id
  in
  let first = session "ses_first_draft"
  and second = session "ses_second_draft" in
  let principal = P.Id.Principal.of_string "pri_draft_fixture" |> ok in
  let other = P.Id.Principal.of_string "pri_other_draft" |> ok in
  let embedded reference ~generation ~principal =
    Session.embedded reference ~generation ~principal
    |> Option.value_exn
    |> Draft.key
    |> ok
  in
  let a = embedded first ~generation:4 ~principal in
  let b = embedded second ~generation:4 ~principal in
  assert (not (Store.Key.equal a b));
  assert (not (Store.Key.equal a (embedded first ~generation:5 ~principal)));
  assert (not (Store.Key.equal a (embedded first ~generation:4 ~principal:other)));
  let account =
    P.Principal.create
      ~id:principal
      ~authentication_kind:"local.fixture"
      ~scopes:P.Scope.Set.empty
      ~attributes:[]
    |> ok
  in
  let descriptor =
    Profile.create_descriptor
      ~home:(Some home)
      ~name:"Fixture host"
      ~endpoint:"http://127.0.0.1:9"
      ~daemon_credential_file:None
    |> ok
  in
  let proposed =
    Profile.confirm
      descriptor
      ~authority:(Profile.Authority.of_identity ~server ~principal:account)
    |> ok
  in
  let approval = Profile.approve proposed ~env in
  let key_of approval =
    Session.named first ~generation:4 ~profile:approval
    |> Option.value_exn
    |> Draft.key
    |> ok
  in
  let named = key_of approval in
  let reapproved = key_of (Profile.approve proposed ~env) in
  assert (not (Store.Key.equal named reapproved));
  assert (not (Store.Key.equal named a));
  let yes () = true in
  let no () = false in
  let draft_allowed = ref true in
  let current () = !draft_allowed in
  let drafts = Drafts.create () in
  let admit ?(current = current) drafts ~key ~reference ~origin ~unsent =
    admit drafts ~key ~reference ~principal ~origin ~current ~check:current ~unsent
  in
  let embedded_origin = Desktop_session_pool.Origin.embedded in
  let named_origin = Desktop_session_pool.Origin.named_approval () in
  let a_entry, _ =
    admit drafts ~key:a ~reference:first ~origin:embedded_origin ~unsent:yes
  in
  let b_entry, _ =
    admit drafts ~key:b ~reference:second ~origin:embedded_origin ~unsent:no
  in
  let n_entry, _ =
    admit drafts ~key:named ~reference:first ~origin:named_origin ~unsent:yes
  in
  List.iter [ a_entry; b_entry; n_entry ] ~f:(fun entry ->
    Entry.set_checkpoint entry (Known None);
    Entry.update entry (snapshot 1L directed);
    Entry.set_bookmark entry (Draft.Bookmark.create bookmark ~offset:29.25));
  assert (Option.is_none (Store.observe (store ()) a |> ok));
  let captured = Draft.plan_quit drafts (store ()) ~keep:true |> ok in
  assert (Draft.still_current captured ());
  draft_allowed := false;
  assert (not (Draft.still_current captured ()));
  draft_allowed := true;
  let forward = selection ~anchor:2 ~head:8 in
  Entry.update a_entry (snapshot 2L forward);
  assert (not (Draft.still_current captured ()));
  Entry.update a_entry (snapshot 3L directed);
  let apply plan =
    let store = store () in
    let review = Store.review store |> ok in
    Store.apply
      ~review
      store
      (Draft.changes plan)
      ~still_current:(Draft.still_current plan)
    |> ok
  in
  let selected = Draft.plan_quit drafts (store ()) ~keep:true |> ok in
  assert (List.length (Draft.changes selected) = 2);
  apply selected;
  assert (Option.is_none (Store.observe (store ()) b |> ok));
  let discarded = Drafts.create () in
  let discarded_entry, _ =
    admit discarded ~key:b ~reference:second ~origin:embedded_origin ~unsent:yes
  in
  Entry.set_checkpoint discarded_entry (Known None);
  Entry.update discarded_entry (snapshot 1L directed);
  let older = Draft.plan_quit discarded (store ()) ~keep:true |> ok in
  let review = Store.review (store ()) |> ok in
  draft_allowed := false;
  assert (Result.is_error (Draft.plan_quit discarded (store ()) ~keep:true));
  let decision = Draft.plan_quit discarded (store ()) ~keep:false |> ok in
  (match Draft.changes decision with
   | [ Discard { key; previous = None } ] -> assert (Store.Key.equal key b)
   | _ -> failwith "discard did not fence an older review of an absent draft");
  apply decision;
  draft_allowed := true;
  (match
     Store.apply
       ~review
       (store ())
       (Draft.changes older)
       ~still_current:(Draft.still_current older)
   with
   | Error Changed -> ()
   | _ -> failwith "an older review resurrected an explicitly discarded draft");
  let cold = Drafts.create () in
  let mounted () = true in
  let absent key origin =
    let entry, authority = admit cold ~key ~reference:first ~origin ~unsent:yes in
    match Draft.load (store ()) authority entry ~still_mounted:mounted with
    | Some (Known None, None) -> ()
    | _ -> failwith "different authority recovered a Conversation draft"
  in
  absent reapproved named_origin;
  absent (embedded first ~generation:5 ~principal) embedded_origin;
  absent (embedded first ~generation:4 ~principal:other) embedded_origin;
  let restore entry payload =
    Entry.restore
      entry
      ~text:(Draft.Payload.text payload)
      ~selection:(Draft.Payload.selection payload)
      ~bookmark:(Draft.Payload.bookmark payload);
    assert (Entry.restored entry)
  in
  let recovered key origin =
    let entry, authority = admit cold ~key ~reference:first ~origin ~unsent:yes in
    let load () = Draft.load (store ()) authority entry ~still_mounted:mounted in
    draft_allowed := false;
    assert (Option.is_none (load ()));
    draft_allowed := true;
    let checkpoint, payload = load () |> Option.value_exn in
    let payload = Option.value_exn payload in
    assert (String.equal (Draft.Payload.text payload) text);
    assert (Input.Selection.equal (Draft.Payload.selection payload) directed);
    assert (Option.is_some (Draft.Payload.bookmark payload));
    Entry.set_checkpoint entry checkpoint;
    restore entry payload;
    entry, load
  in
  let mixed = Drafts.create () in
  let inactive, inactive_owner =
    admit mixed ~key:a ~reference:first ~origin:embedded_origin ~unsent:yes
  in
  let checkpoint, payload =
    Draft.load (store ()) inactive_owner inactive ~still_mounted:mounted
    |> Option.value_exn
  in
  Entry.set_checkpoint inactive checkpoint;
  restore inactive (Option.value_exn payload);
  let active, _ =
    admit mixed ~key:named ~reference:first ~origin:named_origin ~current:yes ~unsent:yes
  in
  let unopened = Store.observe (store ()) named |> ok in
  Entry.set_checkpoint active (Known unopened);
  Entry.update active (snapshot ~text:"volatile edit" 1L (selection ~anchor:0 ~head:0));
  let previous = Entry.restored_revision inactive in
  let review = Store.review (store ()) |> ok in
  draft_allowed := false;
  let discard = Draft.plan_quit mixed (store ()) ~keep:false |> ok in
  (match Draft.changes discard with
   | [ Discard { key; previous = revision } ] ->
     assert (Store.Key.equal key a);
     assert (Option.equal Store.equal_revision previous revision)
   | _ -> failwith "Discard must retire only the delivered predecessor");
  let contents = Store.read (store ()) a (Option.value_exn previous) |> ok in
  Store.apply
    ~review
    (store ())
    [ Keep { key = a; previous; contents } ]
    ~still_current:yes
  |> ok;
  (match
     Store.apply
       ~review
       (store ())
       (Draft.changes discard)
       ~still_current:(Draft.still_current discard)
   with
   | Error Changed -> ()
   | _ -> failwith "Discard must respect a concurrent predecessor replacement");
  let replacement = Store.observe (store ()) a |> ok in
  assert (Option.is_some replacement);
  assert (not (Option.equal Store.equal_revision previous replacement));
  apply (Draft.plan_quit mixed (store ()) ~keep:false |> ok);
  assert (Option.equal Store.equal_revision replacement (Store.observe (store ()) a |> ok));
  assert (Option.equal Store.equal_revision unopened (Store.observe (store ()) named |> ok));
  draft_allowed := true;
  apply (Draft.plan_quit discarded (store ()) ~keep:true |> ok);
  let cleared = Drafts.create () in
  let restored, authority =
    admit cleared ~key:b ~reference:second ~origin:embedded_origin ~unsent:yes
  in
  let checkpoint, payload =
    Draft.load (store ()) authority restored ~still_mounted:mounted |> Option.value_exn
  in
  let payload = Option.value_exn payload in
  Entry.set_checkpoint restored checkpoint;
  assert (not (Drafts.requires_quit_review cleared));
  restore restored payload;
  Entry.update restored (snapshot ~text:"" 2L (selection ~anchor:0 ~head:0));
  assert (not (Entry.restored restored));
  assert (Drafts.requires_quit_review cleared);
  let unread, _ =
    admit cleared ~key:a ~reference:first ~origin:embedded_origin ~unsent:yes
  in
  let unread_revision = Store.observe (store ()) a |> ok in
  assert (Option.is_some unread_revision);
  Entry.set_checkpoint unread (Known unread_revision);
  let cleared_revision = Store.observe (store ()) b |> ok |> Option.value_exn in
  List.iter [ false; true ] ~f:(fun keep ->
    let plan = Draft.plan_quit cleared (store ()) ~keep |> ok in
    match Draft.changes plan with
    | [ Discard { key; previous = Some previous } ] ->
      assert (Store.Key.equal key b && Store.equal_revision previous cleared_revision);
      if keep then apply plan
    | _ -> failwith "clearing a restored body must retire only its exact predecessor");
  assert (Option.is_none (Store.observe (store ()) b |> ok));
  assert (
    Option.equal Store.equal_revision unread_revision (Store.observe (store ()) a |> ok));
  for index = 1 to Drafts.capacity - 1 do
    let reference = session (sprintf "ses_pressure_%d" index) in
    let entry =
      Drafts.open_entry
        cleared
        ~origin:embedded_origin
        ~principal
        ~reference
        ~on_change:ignore
      |> Option.value_exn
    in
    Entry.update entry (snapshot 1L directed)
  done;
  assert (List.exists (Drafts.entries cleared) ~f:(phys_equal restored));
  assert (not (List.exists (Drafts.entries cleared) ~f:(phys_equal unread)));
  assert (not (Drafts.can_open cleared ~origin:embedded_origin ~principal ~reference:None));
  let local_entry, local_load = recovered a embedded_origin in
  Draft.retire_before_send (store ()) local_entry ~still_current:mounted |> ok;
  (match local_load () with
   | Some (Known None, None) -> ()
   | _ -> failwith "retired outgoing body remains recoverable");
  let _, named_load = recovered named named_origin in
  apply (Draft.plan_quit cold (store ()) ~keep:false |> ok);
  match named_load () with
  | Some (Known None, None) -> ()
  | _ -> failwith "discarded named draft remains recoverable"
;;

let () =
  payload ();
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run (fun env ->
    let home =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-conversation-draft-XXXXXX")
    in
    let directory = Eio.Path.(Eio.Stdenv.fs env / home) in
    Exn.protect ~finally:(fun () -> Eio.Path.rmtree directory) ~f:(fun () -> run env home));
  print_endline
    "Conversation draft checkpoint: exact committed bytes, directed selection, \
     re-admission and retirement verified"
;;
