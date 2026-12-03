open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module M = Library_mutations
module Authority = Library_service.Scope
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Form_id = Unique_id.Int ()
module Runtime = Library_manage_runtime

type page =
  | Manage of P.Session_catalog.t
  | Organize of M.group_kind * M.group option
  | Create_group of M.group_kind
  | Rename_group of M.group
  | Verify_delete of M.group
  | Confirm_archive of P.Session_catalog.t
  | Confirm_remove of Runtime.removal
  | Confirm_restore of P.Session_catalog.t
  | Confirm_resume of P.Session_catalog.t

type retention_action =
  | Archive
  | Remove
  | Restore
  | Resume
[@@deriving equal]

type form =
  { id : Form_id.t
  ; page : page
  ; return_to : form option
  ; authority : Authority.t
  ; runtime : Runtime.t option
  ; mutable error : P.Error.t option
  ; mutable exported : bool
  ; mutable working : bool
  ; mutable pending : Authority.pending option
  ; members : P.Session_catalog.t Library_pages.t
  ; mutable name_draft : string option
  ; mutable tags_draft : string option
  ; mutable return_to_retention : retention_action option
  ; mutable draft_epoch : int
  ; mutable project : P.Id.Project.t option
  ; mutable collections : P.Id.Collection.t list
  }

type t =
  { browser : Library_browser.t
  ; owners : Desktop_manage_owners.t
  ; scope : Scope.t
  ; clock : Eio_unix.Stdenv.base
  ; current : unit -> bool
  ; changed : unit -> unit
  ; on_removed : authority:Authority.t -> P.Session_lifecycle.Expected.t -> unit
  ; mutable form : form option
  ; mutable panel_open : bool
  ; mutable fenced : bool
  ; mutable view_token : unit ref
  ; mutable form_request : unit ref
  ; mutable row_focus : (Authority.t * P.Id.Session.t) option
  }

let create ~browser ~owners ~scope ~clock ~current ~changed ~on_removed =
  { browser
  ; owners
  ; scope
  ; clock
  ; current
  ; changed
  ; on_removed
  ; form = None
  ; panel_open = false
  ; fenced = false
  ; view_token = ref ()
  ; form_request = ref ()
  ; row_focus = None
  }
;;

let id f = f.id
let page f = f.page
let error f = f.error
let runtime f = f.runtime
let return_to_retention f = f.return_to_retention

let focus_row t authority =
  Option.bind t.row_focus ~f:(fun (original, id) ->
    Option.some_if (phys_equal original authority && Authority.is_current authority) id)
;;

let attached_archive f =
  match f.page, f.return_to with
  | Confirm_archive row, Some parent ->
    (match M.archive_path row with
     | Some Attached -> Option.map parent.runtime ~f:(fun runtime -> runtime, row)
     | _ -> None)
  | _ -> None
;;

let pending f =
  Option.is_some f.pending
  || (match f.page with
      | Confirm_remove review -> Runtime.removal_pending review
      | _ -> false)
  || Option.exists (attached_archive f) ~f:(fun (runtime, _) ->
    Runtime.archive_pending runtime)
;;

let working f =
  f.working || Option.exists f.runtime ~f:(fun r -> (Runtime.presentation r).busy)
;;

let removal f =
  match f.page, f.return_to with
  | Confirm_remove review, Some parent ->
    Option.map parent.runtime ~f:(fun runtime -> runtime, review)
  | _ -> None
;;

let can_confirm_removal f review =
  pending f
  || ((not
         (Option.exists f.error ~f:(fun error ->
            match error.P.Error.code with
            | Conflict
            | Invalid_state
            | Session_not_found
            | Permission_denied
            | Unauthenticated -> true
            | _ -> false)))
      && Option.exists f.return_to ~f:(fun parent ->
        Option.exists parent.runtime ~f:(fun runtime ->
          Runtime.removal_current runtime review)))
;;

let edit_epoch f = Option.value_map f.runtime ~default:0 ~f:Runtime.review_epoch

let synchronize f =
  let epoch = edit_epoch f in
  if not (Int.equal epoch f.draft_epoch)
  then (
    f.draft_epoch <- epoch;
    f.name_draft <- None;
    f.tags_draft <- None;
    Option.iter f.runtime ~f:(fun runtime ->
      let values = (Runtime.reviewed runtime).effective_organization in
      f.project <- values.project_id;
      f.collections <- values.collection_ids))
;;

let project f =
  synchronize f;
  f.project
;;

let collections f =
  synchronize f;
  f.collections
;;

let in_flight t = Option.exists t.form ~f:(fun f -> f.working || pending f)
let same_form t form = Option.exists t.form ~f:(phys_equal form)

let visible_authority t form =
  Option.filter (Library_browser.authority t.browser) ~f:(fun current ->
    t.current ()
    && Authority.is_current current
    && (phys_equal current form.authority
        || (pending form && Authority.same_approval current form.authority)))
;;

let shown t form = t.panel_open && Option.is_some (visible_authority t form)
let allows f scope = Authority.has_scope f.authority scope
let supports f feature = Authority.has_feature f.authority feature

let presentation t =
  Option.filter t.form ~f:(fun form ->
    shown t form
    || (t.panel_open && t.fenced && t.current () && Option.is_some form.runtime))
;;

let hidden_request t = in_flight t && Option.is_none (presentation t)

let can_show_request t =
  hidden_request t
  && Option.exists t.form ~f:(fun form -> Option.is_some (visible_authority t form))
;;

let show_request t =
  Effect.of_thunk (fun () ->
    if can_show_request t
    then (
      t.panel_open <- true;
      t.changed ()))
;;

let group_name = function
  | M.Project_row row -> P.Organization_group.Name.to_string row.name
  | Collection_row row -> P.Organization_group.Name.to_string row.name
;;

let initial_name f =
  synchronize f;
  match f.page with
  | Manage row ->
    let row = Option.value_map f.runtime ~default:row ~f:Runtime.reviewed in
    Option.first_some f.name_draft row.session.spec.display_name
    |> Option.value ~default:""
  | Rename_group group -> group_name group
  | _ -> ""
;;

let initial_tags f =
  synchronize f;
  match f.page with
  | Manage row ->
    let row = Option.value_map f.runtime ~default:row ~f:Runtime.reviewed in
    Option.value f.tags_draft ~default:(Library_session_edits.tags row.session)
  | _ -> ""
;;

let page_members t form direction =
  let query = function
    | M.Project_row row ->
      P.Session_organization.Query.create ~project:(Project row.id) ~collection_all_of:[]
    | Collection_row row ->
      P.Session_organization.Query.create ~project:Any ~collection_all_of:[ row.id ]
  in
  match form.page with
  | Organize (_, Some group) when same_form t form && shown t form ->
    Option.iter (Library_pages.open_page form.members direction) ~f:(fun request ->
      let original = form.authority in
      let current () = same_form t form && shown t form in
      let scope = Authority.restrict original ~current in
      let f () =
        let open Result.Let_syntax in
        let%bind organization = query group in
        let list =
          Library_service.catalog_query ~organization ~workspace_id:None ~archive:Active
        in
        Library_service.sessions
          scope
          { list with page = { list.page with cursor = Library_pages.cursor request } }
      in
      let apply result =
        if current ()
        then (
          match
            Authority.publish scope (fun () ->
              if Library_pages.finish form.members request result then t.changed ())
          with
          | Ok () -> ()
          | Error error when current () -> Library_browser.deny t.browser error
          | Error _ -> ())
      in
      let on_result result =
        Effect.of_thunk (fun () ->
          let result =
            Result.join
              (Result.map_error result ~f:(fun _ ->
                 P.Error.invalid_request "The group members could not be read."))
          in
          match
            Scope.start
              t.scope
              ~f:(fun () -> apply result)
              ~on_result:(fun _ -> Effect.Ignore)
          with
          | Ok _ -> ()
          | Error _ when current () ->
            Library_pages.fence
              form.members
              (P.Error.create
                 Interrupted
                 ~message:"The app is closing."
                 ~retryable:false
                 ());
            t.changed ()
          | Error _ -> ())
      in
      match Scope.start t.scope ~f ~on_result with
      | Ok _ -> t.changed ()
      | Error _ ->
        Library_pages.fence
          form.members
          (P.Error.create Interrupted ~message:"The app is closing." ~retryable:false ());
        t.changed ())
  | _ -> ()
;;

let members form = Library_pages.state form.members

let members_paging form =
  ( Library_pages.can_restart form.members
  , Library_pages.can_previous form.members
  , Library_pages.can_next form.members )
;;

let move_members t form direction =
  Effect.of_thunk (fun () -> page_members t form direction)
;;

let activate_on t ~authority ~still_selected ~return_to page =
  Effect.of_thunk (fun () ->
    let eligible () =
      t.current ()
      && still_selected ()
      && (not (in_flight t))
      && Option.exists (Library_browser.authority t.browser) ~f:(phys_equal authority)
    in
    if eligible ()
    then (
      let request = ref () in
      t.form_request <- request;
      let current () = phys_equal request t.form_request && eligible () in
      let f () =
        if current ()
        then (
          match
            Authority.publish authority (fun () ->
              if current ()
              then (
                let project, collections =
                  match page with
                  | Manage row ->
                    ( row.effective_organization.project_id
                    , row.effective_organization.collection_ids )
                  | _ -> None, []
                in
                let id = Form_id.create () in
                let runtime =
                  match page with
                  | Manage row ->
                    let current () =
                      Option.exists t.form ~f:(fun selected ->
                        shown t selected
                        && (Form_id.equal id selected.id
                            || Option.exists selected.return_to ~f:(fun parent ->
                              Form_id.equal id parent.id)))
                    in
                    Some
                      (Runtime.create
                         ~owners:t.owners
                         ~scope:t.scope
                         ~authority
                         ~row
                         ~current
                         ~changed:t.changed
                         ~refresh:(fun () -> Library_browser.refresh t.browser))
                  | _ -> None
                in
                let form =
                  { id
                  ; runtime
                  ; page
                  ; return_to
                  ; authority
                  ; exported = false
                  ; error = None
                  ; working = false
                  ; pending = None
                  ; members = Library_pages.create ()
                  ; name_draft = None
                  ; tags_draft = None
                  ; return_to_retention = None
                  ; draft_epoch = 0
                  ; project
                  ; collections
                  }
                in
                Option.iter t.form ~f:(fun prior ->
                  Option.iter prior.runtime ~f:(fun runtime ->
                    if Option.exists return_to ~f:(phys_equal prior)
                    then Runtime.suspend runtime
                    else Runtime.retire runtime));
                t.form <- Some form;
                t.row_focus <- None;
                t.panel_open <- true;
                t.fenced <- false;
                t.changed ()))
          with
          | Ok () -> ()
          | Error error when current () -> Library_browser.deny t.browser error
          | Error _ -> ())
      in
      let on_result _ =
        Effect.of_thunk (fun () ->
          if phys_equal request t.form_request
          then
            Option.iter t.form ~f:(fun form ->
              page_members t form First;
              Option.iter form.runtime ~f:Runtime.observe))
      in
      match Scope.start t.scope ~f ~on_result with
      | Ok _ -> ()
      | Error _ when current () ->
        t.view_token <- ref ();
        t.panel_open <- false;
        t.form <- None;
        Library_browser.deny
          t.browser
          (P.Error.create Interrupted ~message:"The app is closing." ~retryable:false ())
      | Error _ -> ()))
;;

let activate t ~authority page =
  activate_on t ~authority ~still_selected:(fun () -> true) ~return_to:None page
;;

let advance t form page =
  let return_to =
    match form.page, page with
    | Organize _, (Create_group _ | Rename_group _ | Verify_delete _)
    | ( Manage _
      , (Confirm_archive _ | Confirm_remove _ | Confirm_restore _ | Confirm_resume _) ) ->
      Some form
    | _ -> None
  in
  activate_on
    t
    ~authority:form.authority
    ~still_selected:(fun () -> same_form t form && shown t form)
    ~return_to
    page
;;

let review_removal t form =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if same_form t form && shown t form && not (in_flight t)
       then
         Option.value_map form.runtime ~default:Effect.Ignore ~f:(fun runtime ->
           match Runtime.review_removal runtime with
           | Ok review -> advance t form (Confirm_remove review)
           | Error _ ->
             Runtime.resume runtime ~review:false;
             Effect.Ignore)
       else Effect.Ignore))
    ~f:Fn.id
;;

let hide t =
  t.view_token <- ref ();
  t.form_request <- ref ();
  t.panel_open <- false;
  t.fenced <- false;
  t.row_focus <- None;
  Option.iter t.form ~f:(fun form ->
    Option.iter form.runtime ~f:Runtime.retire;
    Option.iter form.return_to ~f:(fun parent ->
      Option.iter parent.runtime ~f:Runtime.suspend));
  if not (in_flight t) then t.form <- None
;;

let fence t =
  match t.form with
  | Some { runtime = Some runtime; _ } when t.panel_open && t.current () ->
    t.form_request <- ref ();
    t.view_token <- ref ();
    t.fenced <- true;
    Runtime.retire runtime
  | _ -> hide t
;;

let dismiss t =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match t.form with
       | Some form when shown t form && not (in_flight t) ->
         (match form.return_to with
          | Some parent ->
            t.form <- Some parent;
            parent.return_to_retention
            <- (match form.page with
                | Confirm_archive _ -> Some Archive
                | Confirm_remove _ -> Some Remove
                | Confirm_restore _ -> Some Restore
                | Confirm_resume _ -> Some Resume
                | _ -> None);
            (match parent.runtime with
             | Some runtime -> Runtime.resume runtime ~review:false
             | None -> ());
            t.changed ();
            Effect.Ignore
          | None ->
            hide t;
            (match form.page with
             | Manage row -> t.row_focus <- Some (form.authority, row.session.id)
             | _ -> ());
            t.changed ();
            Effect.Ignore)
       | Some _ | None ->
         hide t;
         t.changed ();
         Effect.Ignore))
    ~f:Fn.id
;;

let edit t form f =
  Effect.of_thunk (fun () ->
    if same_form t form && shown t form && not (in_flight t)
    then (
      f ();
      form.error <- None;
      t.changed ()))
;;

let set_project t form project = edit t form (fun () -> form.project <- project)

let toggle_collection t form collection ~selected =
  edit t form (fun () ->
    let other =
      List.filter form.collections ~f:(fun id ->
        not (P.Id.Collection.equal id collection))
    in
    form.collections <- (if selected then collection :: other else other))
;;

let view_group t form group ~title =
  if same_form t form && shown t form
  then Library_browser.group t.browser ~authority:form.authority group ~title
  else Effect.Ignore
;;

let request f ~name ~tags =
  let open Result.Let_syntax in
  let group_name () = P.Organization_group.Name.create (String.strip name) in
  match f.page with
  | Manage _ | Organize _ | Confirm_remove _ -> Ok None
  | Create_group kind ->
    let%map name = group_name () in
    Some (M.Create_group (kind, name))
  | Rename_group group ->
    let%map name = group_name () in
    Some (M.Rename_group (group, name))
  | Verify_delete group -> Ok (Some (M.Delete_group group))
  | Confirm_archive row -> Ok (Some (M.Archive row))
  | Confirm_restore row -> Ok (Some (M.Restore row))
  | Confirm_resume row -> Ok (Some (M.Resume row))
;;

let failure message = P.Error.create Interrupted ~message ~retryable:true ()

let focus_surviving_row t form review =
  let removed = (Runtime.removal_row review).session.id in
  let open Option.Let_syntax in
  let%bind authority = visible_authority t form in
  let%bind library = Library_browser.view t.browser in
  let page =
    match library.sessions with
    | Ready page -> Some page
    | Loading page | Failed { last_authorized = page; _ } -> page
    | Unloaded -> None
  in
  let%bind page = page in
  let%map row =
    List.find page.items ~f:(fun (row : P.Session_catalog.t) ->
      not (P.Id.Session.equal removed row.session.id))
  in
  authority, row.session.id
;;

let deliver t form result =
  if same_form t form
  then (
    form.working <- false;
    form.error <- None;
    (match result with
     | Ok (Authority.Settled (Ok ())) ->
       Option.iter form.return_to ~f:(fun parent ->
         Option.iter parent.runtime ~f:Runtime.retire);
       (match removal form with
        | Some (runtime, review) ->
          t.row_focus <- focus_surviving_row t form review;
          Runtime.retire_removed runtime review;
          let expected = Runtime.removal_expected review in
          Library_browser.session_removed t.browser ~authority:form.authority expected;
          t.on_removed ~authority:form.authority expected
        | None ->
          let deleted =
            match form.page with
            | Verify_delete (Project_row row) -> Some (Library_browser.Project row.id)
            | Verify_delete (Collection_row row) ->
              Some (Library_browser.Collection row.id)
            | _ -> None
          in
          Library_browser.organizer_committed t.browser ~authority:form.authority ~deleted);
       t.form <- None
     | Ok (Settled (Error error)) ->
       form.pending <- None;
       form.error <- Some error
     | Ok (Uncertain pending) ->
       form.pending <- Some pending;
       form.error <- Some (failure "The result is unknown. Check the original receipt.")
     | Error _ -> form.error <- Some (failure "The runtime request did not finish."));
    if (not t.panel_open) && not (in_flight t)
    then (
      Option.iter form.return_to ~f:(fun parent ->
        Option.iter parent.runtime ~f:Runtime.retire);
      t.form <- None);
    t.changed ())
;;

let run t form f =
  form.working <- true;
  form.error <- None;
  let on_result result =
    Effect.of_thunk (fun () ->
      (* Keep the original outcome even if this form has left the window. *)
      deliver t form result)
  in
  (match Scope.start t.scope ~f ~on_result with
   | Ok _ -> ()
   | Error _ ->
     form.working <- false;
     form.error <- Some (failure "The app is closing."));
  t.changed ()
;;

let submit t form ~name ~tags =
  Effect.of_thunk (fun () ->
    if same_form t form && shown t form && not form.working
    then (
      match attached_archive form, form.pending with
      | Some (runtime, row), _ ->
        run t form (fun () ->
          Authority.Settled
            (Runtime.archive runtime row ~current:(fun () ->
               same_form t form && shown t form)))
      | None, Some pending ->
        run t form (fun () ->
          match visible_authority t form with
          | None -> Authority.Uncertain pending
          | Some authority ->
            (match Authority.reconcile authority pending with
             | Ok (Committed _) -> Settled (Ok ())
             | Ok (Failed error) -> Settled (Error error)
             | Ok (Missing | Unavailable | Pending _) | Error _ -> Uncertain pending))
      | None, None ->
        (match removal form, request form ~name ~tags with
         | Some (runtime, review), _ when can_confirm_removal form review ->
           run t form (fun () ->
             Runtime.remove runtime review ~current:(fun () ->
               same_form t form && shown t form))
         | Some _, _ -> ()
         | None, Error error ->
           form.error <- Some error;
           t.changed ()
         | None, Ok None ->
           t.form <- None;
           t.changed ()
         | None, Ok (Some request) ->
           let token = t.view_token in
           let current () =
             phys_equal token t.view_token && same_form t form && shown t form
           in
           let authority = Authority.restrict form.authority ~current in
           run t form (fun () -> M.execute authority request))))
;;

let edit_text t form field text =
  Effect.of_thunk (fun () ->
    if
      same_form t form
      && shown t form
      && Option.exists form.runtime ~f:(fun runtime ->
        (Runtime.presentation runtime).editable)
    then (
      synchronize form;
      match field with
      | `Name -> form.name_draft <- Some text
      | `Tags -> form.tags_draft <- Some text))
;;

let save_details t form ~name ~tags =
  if same_form t form && shown t form
  then
    Option.value_map form.runtime ~default:Effect.Ignore ~f:(fun runtime ->
      Runtime.save runtime ~name ~tags ~project:form.project ~collections:form.collections)
  else Effect.Ignore
;;

let exported form = form.exported

let export t form ~window =
  let open Effect.Let_syntax in
  let%bind selected =
    Effect.of_thunk (fun () ->
      let target =
        match form.page with
        | Manage row -> Some row
        | Confirm_remove review -> Some (Runtime.removal_row review)
        | _ -> None
      in
      match target with
      | Some row
        when same_form t form
             && shown t form
             && (not (in_flight t))
             && allows form P.Scope.View_session_transcript ->
        form.working <- true;
        form.exported <- false;
        form.error <- None;
        t.changed ();
        Some (row, t.view_token)
      | _ -> None)
  in
  match selected with
  | None -> Effect.Ignore
  | Some (row, token) ->
    let current () =
      phys_equal token t.view_token
      && same_form t form
      && shown t form
      && Scope.is_active (Gpuio_eio.App.Window.scope window)
    in
    let finish outcome =
      if same_form t form
      then (
        form.working <- false;
        if current ()
        then (
          match outcome with
          | Ok exported -> form.exported <- exported
          | Error error -> form.error <- Some error)
        else if not t.panel_open
        then t.form <- None;
        t.changed ())
    in
    let%bind choice = Library_transcript.choose window in
    Effect.of_thunk (fun () ->
      match choice with
      | Error error -> finish (Error error)
      | Ok None -> finish (Ok false)
      | Ok (Some _) when not (current ()) -> finish (Ok false)
      | Ok (Some destination) ->
        let authority = Authority.restrict form.authority ~current in
        let f () = Library_transcript.save authority ~env:t.clock ~row ~destination in
        let on_result result =
          Effect.of_thunk (fun () ->
            match result with
            | Ok result -> finish (Result.map result ~f:(fun () -> true))
            | Error _ -> finish (Error (failure "The export did not finish.")))
        in
        (match Scope.start t.scope ~f ~on_result with
         | Ok _ -> ()
         | Error _ -> finish (Error (failure "The app is closing."))))
;;
