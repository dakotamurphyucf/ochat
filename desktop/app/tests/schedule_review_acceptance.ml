open! Core
module P = Agent_protocol
module Form = Desktop_schedule_form
module Review = Desktop_schedule_review

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let reference =
  P.Session_ref.create
    ~server_id:(P.Id.Server.of_string "srv_review" |> ok)
    ~session_id:(P.Id.Session.of_string "ses_review" |> ok)
;;

let basis : P.Recurrence_query.Basis.t =
  let observer =
    P.Moderator_observer.
      { script_id = "scheduled_review"; source_sha256 = String.make 64 'a' }
  in
  { session = reference
  ; generation = 0
  ; state_revision = 40L
  ; catalog_revision = 8L
  ; lifecycle_revision = P.Session_lifecycle.Revision.one
  ; automatic = true
  ; source =
      Some (P.Run_source.create ~observer ~generation:0 ~installation_epoch:1L |> ok)
  ; availability = Active
  }
;;

let authored form =
  let form = Form.choose_target form Authored_worker in
  let form = Form.edit_text form Worker "review_worker" in
  Form.choose_late form Catch_up
;;

let exact_form ~rule ~start ~count ~grace =
  let form = authored (Form.create None) in
  let form = Form.choose_rule form rule in
  let form = Form.edit_text form Start_date start in
  let form = Form.edit_text form Grace grace in
  Form.choose_catch_up form count
;;

let test_live_edits () =
  let review = Review.create ~basis None in
  Review.update review (fun _ ->
    exact_form ~rule:Weekdays ~start:"2030-01-02" ~count:32 ~grace:"60001");
  let begin_save () =
    let expected = Review.draft review in
    expected, Review.begin_collection review ~expected |> Option.value_exn
  in
  let expected, collection = begin_save () in
  let original_collection = collection in
  assert (not (Review.can_submit review || Review.can_refresh review || Review.busy review));
  assert (Option.is_none (Review.begin_collection review ~expected));
  Review.update review (fun state ->
    let state = Form.toggle_weekday state Sun in
    let state = Form.choose_end_date state (Some (Date.of_string "2030-01-13")) in
    Form.edit_text state Grace "60007");
  (match Review.capture review collection ~reference (Ok expected) with
   | Error
       (Review_unavailable
          "Schedule changed while preparing to save. Review your edits and save again.")
     -> ()
   | _ -> failwith "changed review must reject the stale capture");
  let retained = Review.draft review in
  assert (Set.mem (Form.weekdays retained) Sun);
  assert (
    Option.equal Date.equal (Form.end_date retained) (Some (Date.of_string "2030-01-13")));
  assert (String.equal (Form.text retained Grace) "60007");
  assert (Option.is_none (Review.begin_collection review ~expected));
  assert (Review.can_submit review && Review.can_refresh review);
  let expected, collection = begin_save () in
  Review.mark_composing review;
  (match Review.capture review collection ~reference (Ok expected) with
   | Error (Review_unavailable _) -> ()
   | _ -> failwith "late IME draft must reject collection");
  let expected, collection = begin_save () in
  let new_basis = { basis with catalog_revision = 12L } in
  Review.refresh review (Some { basis = new_basis; value = []; can_create = true });
  (match Review.capture review collection ~reference (Ok expected) with
   | Error (Review_unavailable _) -> ()
   | _ -> failwith "a refreshed basis must reject earlier snapshots");
  let expected, collection = begin_save () in
  (match Review.capture review original_collection ~reference (Ok expected) with
   | Error Stale_collection -> ()
   | _ -> failwith "an old finish must not clear the active collection");
  assert (not (Review.can_submit review || Review.can_refresh review));
  (match Review.capture review collection ~reference (Ok expected) with
   | Ok (observed, P.Recurrence_control.Action.Create { capture; _ }) ->
     assert (Int64.equal observed.catalog_revision 12L);
     assert (Int64.equal (P.Recurrence_policy.grace_ms capture.policy) 60_007L)
   | _ -> failwith "latest explicit Save did not capture the reviewed changes");
  match Review.capture review collection ~reference (Ok expected) with
  | Error Stale_collection -> ()
  | _ -> failwith "duplicate finish must not reissue a command"
;;

let () =
  Mirage_crypto_rng_unix.use_default ();
  test_live_edits ()
;;
