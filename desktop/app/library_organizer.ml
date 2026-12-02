open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module M = Library_mutations
module Authority = Library_service.Scope
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Form_id = Unique_id.Int ()

type page =
  | Manage of P.Session_catalog.t
  | Rename_and_tag of P.Session_catalog.t
  | Membership of P.Session_catalog.t
  | Create_group of M.group_kind
  | Rename_group of M.group
  | Verify_delete of M.group
  | Confirm_archive of P.Session_catalog.t
  | Confirm_restore of P.Session_catalog.t
  | Confirm_resume of P.Session_catalog.t

type form =
  { id : Form_id.t
  ; page : page
  ; authority : Authority.t
  ; mutable error : P.Error.t option
  ; mutable working : bool
  ; mutable pending : Authority.pending option
  ; mutable project : P.Id.Project.t option
  ; mutable collections : P.Id.Collection.t list
  }

type t =
  { browser : Library_browser.t
  ; scope : Scope.t
  ; clock : Eio_unix.Stdenv.base
  ; current : unit -> bool
  ; changed : unit -> unit
  ; mutable form : form option
  ; mutable view_token : unit ref
  ; mutable form_request : unit ref
  }

let create ~browser ~scope ~clock ~current ~changed =
  { browser
  ; scope
  ; clock
  ; current
  ; changed
  ; form = None
  ; view_token = ref ()
  ; form_request = ref ()
  }
;;

let id f = f.id
let page f = f.page
let error f = f.error
let pending f = Option.is_some f.pending
let working f = f.working
let project f = f.project
let collections f = f.collections
let in_flight t = Option.exists t.form ~f:(fun f -> f.working || pending f)
let same_form t form = Option.exists t.form ~f:(phys_equal form)

let visible_authority t form =
  Option.filter (Library_browser.authority t.browser) ~f:(fun current ->
    t.current ()
    && Authority.is_current current
    && (phys_equal current form.authority
        || (pending form && Authority.same_approval current form.authority)))
;;

let shown t form = Option.is_some (visible_authority t form)
let allows f scope = Authority.has_scope f.authority scope
let presentation t = Option.filter t.form ~f:(shown t)

let group_name = function
  | M.Project_row row -> P.Organization_group.Name.to_string row.name
  | Collection_row row -> P.Organization_group.Name.to_string row.name
;;

let initial_name f =
  match f.page with
  | Rename_and_tag row -> Option.value row.session.spec.display_name ~default:""
  | Rename_group group -> group_name group
  | _ -> ""
;;

let initial_tags f =
  match f.page with
  | Rename_and_tag row -> Library_session_edits.tags row.session
  | _ -> ""
;;

let activate_on t ~authority ~still_selected page =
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
                  | Membership row ->
                    ( row.effective_organization.project_id
                    , row.effective_organization.collection_ids )
                  | _ -> None, []
                in
                t.form
                <- Some
                     { id = Form_id.create ()
                     ; page
                     ; authority
                     ; error = None
                     ; working = false
                     ; pending = None
                     ; project
                     ; collections
                     };
                t.changed ()))
          with
          | Ok () -> ()
          | Error error when current () -> Library_browser.deny t.browser error
          | Error _ -> ())
      in
      ignore (Scope.start t.scope ~f ~on_result:(fun _ -> Effect.Ignore))))
;;

let activate t ~authority page =
  activate_on t ~authority ~still_selected:(fun () -> true) page
;;

let advance t form page =
  activate_on
    t
    ~authority:form.authority
    ~still_selected:(fun () -> same_form t form)
    page
;;

let dismiss t =
  Effect.of_thunk (fun () ->
    if not (in_flight t)
    then (
      t.form_request <- ref ();
      t.form <- None;
      t.changed ()))
;;

let hide t =
  t.view_token <- ref ();
  t.form_request <- ref ();
  if not (in_flight t) then t.form <- None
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

let request f ~name ~tags =
  let open Result.Let_syntax in
  let group_name () = P.Organization_group.Name.create (String.strip name) in
  match f.page with
  | Manage _ -> Ok None
  | Create_group kind ->
    let%map name = group_name () in
    Some (M.Create_group (kind, name))
  | Rename_group group ->
    let%map name = group_name () in
    Some (M.Rename_group (group, name))
  | Verify_delete group -> Ok (Some (M.Delete_group group))
  | Rename_and_tag row ->
    let%map patch = Library_session_edits.metadata row.session ~name ~tags in
    Option.map patch ~f:(fun patch -> M.Rename_and_tag (row, patch))
  | Membership row ->
    let%map patch =
      Library_session_edits.organization
        row.effective_organization
        ~project:f.project
        ~collections:f.collections
    in
    Option.map patch ~f:(fun patch -> M.Membership (row, patch))
  | Confirm_archive row -> Ok (Some (M.Archive row))
  | Confirm_restore row -> Ok (Some (M.Restore row))
  | Confirm_resume row -> Ok (Some (M.Resume row))
;;

let failure message = P.Error.create Interrupted ~message ~retryable:true ()

let deliver t form result =
  if same_form t form
  then (
    form.working <- false;
    form.error <- None;
    (match result with
     | Ok (Authority.Settled (Ok ())) ->
       t.form <- None;
       let deleted =
         match form.page with
         | Verify_delete (Project_row row) -> Some (Library_browser.Project row.id)
         | Verify_delete (Collection_row row) -> Some (Library_browser.Collection row.id)
         | _ -> None
       in
       Library_browser.organizer_committed t.browser ~authority:form.authority ~deleted
     | Ok (Settled (Error error)) ->
       form.pending <- None;
       form.error <- Some error
     | Ok (Uncertain pending) ->
       form.pending <- Some pending;
       form.error <- Some (failure "The result is unknown. Check the original receipt.")
     | Error _ -> form.error <- Some (failure "The runtime request did not finish."));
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
      match form.pending with
      | Some pending ->
        run t form (fun () ->
          match visible_authority t form with
          | None -> Authority.Uncertain pending
          | Some authority ->
            (match Authority.reconcile authority pending with
             | Ok (Committed _) -> Settled (Ok ())
             | Ok (Failed error) -> Settled (Error error)
             | Ok (Missing | Unavailable | Pending _) | Error _ -> Uncertain pending))
      | None ->
        (match request form ~name ~tags with
         | Error error ->
           form.error <- Some error;
           t.changed ()
         | Ok None ->
           t.form <- None;
           t.changed ()
         | Ok (Some request) ->
           let token = t.view_token in
           let current () =
             phys_equal token t.view_token && same_form t form && shown t form
           in
           let authority = Authority.restrict form.authority ~current in
           run t form (fun () ->
             M.execute authority ~clock:(Eio.Stdenv.clock t.clock) request))))
;;
