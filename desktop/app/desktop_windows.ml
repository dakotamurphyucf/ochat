open! Core
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Controller = Desktop_session.Controller
module Effect = Bonsai.Effect
module Review_id = Unique_id.Int ()

type review =
  { id : Review_id.t
  ; details : Desktop_quit.review
  ; window : App.Window.t
  }

let make_review window details = { id = Review_id.create (); details; window }

let review_key review =
  Gpuio.Key.of_string_exn ("quit-owned-runtime-" ^ Review_id.to_string review.id)
;;

type phase =
  | Deciding
  | Reviewing of review * string option
  | Committing of review

type pending_quit =
  { mutable phase : phase
  ; complete : Gpuio.Window.Close_decision.t -> unit
  ; changed : unit -> unit
  }

type t =
  { mutable window : App.Window.t option
  ; mutable observer : Controller.Binding.t option
  ; mutable quit : pending_quit option
  }

let create () = { window = None; observer = None; quit = None }
let current t = t.window
let is_current t window = Option.exists t.window ~f:(phys_equal window)

let retire_observer t =
  Option.iter t.observer ~f:Controller.Binding.close;
  t.observer <- None
;;

let settle_quit t decision =
  Option.iter t.quit ~f:(fun pending ->
    t.quit <- None;
    pending.changed ();
    pending.complete decision)
;;

let retire_quit_review t =
  match Option.map t.quit ~f:(fun pending -> pending.phase) with
  | Some (Committing _) -> ()
  | None | Some (Deciding | Reviewing _) -> settle_quit t Keep_open
;;

let bind t window ~on_close =
  if Option.is_some t.window && not (is_current t window) then retire_quit_review t;
  retire_observer t;
  t.window <- Some window;
  let (_unregister : unit -> unit) =
    Scope.on_cancel (App.Window.scope window) (fun () ->
      if is_current t window
      then (
        t.window <- None;
        retire_quit_review t;
        retire_observer t;
        on_close ()))
    |> Or_error.ok_exn
  in
  ()
;;

let observe t ~window ~session ~is_current:mounted ~changed ~failed =
  retire_observer t;
  match Controller.bind (Desktop_session.controller session) with
  | Error error -> failed error
  | Ok binding ->
    t.observer <- Some binding;
    let scope = App.Window.scope window in
    let queued = ref false in
    let wake () =
      if not !queued
      then (
        queued := true;
        Scope.Expert.enqueue scope (fun () ->
          queued := false;
          if
            is_current t window
            && mounted ()
            && Option.exists t.observer ~f:(phys_equal binding)
            && Option.is_some (Controller.Binding.read binding)
          then changed ()))
    in
    let rec watch current =
      let next =
        Controller.Binding.await_after binding (Controller.State.revision current)
      in
      Option.iter next ~f:(fun current ->
        wake ();
        watch current)
    in
    Scope.start
      scope
      ~f:(fun () -> Option.iter (Controller.Binding.read binding) ~f:watch)
      ~on_result:(fun _ -> Effect.Ignore)
    |> ignore
;;

type review_status =
  | Ready of string option
  | Working

let review t =
  match Option.map t.quit ~f:(fun pending -> pending.phase) with
  | Some (Reviewing (review, error)) when is_current t review.window ->
    Some (review, review.details, Ready error)
  | Some (Committing review) when is_current t review.window ->
    Some (review, review.details, Working)
  | None | Some (Deciding | Reviewing _ | Committing _) -> None
;;

let current_quit t pending = Option.exists t.quit ~f:(phys_equal pending)

let current_review t (review : review) =
  is_current t review.window && not (App.Window.is_closed review.window)
;;

let keep_open t review =
  Effect.of_thunk (fun () ->
    match Option.map t.quit ~f:(fun pending -> pending.phase) with
    | Some (Reviewing (current, _)) when Review_id.equal review.id current.id ->
      settle_quit t Keep_open
    | None | Some (Deciding | Reviewing _ | Committing _) -> ())
;;

let confirm_quit t review ~commit ~refresh =
  let open Effect.Let_syntax in
  let%bind pending =
    Effect.of_thunk (fun () ->
      Option.bind t.quit ~f:(fun pending ->
        match pending.phase with
        | Reviewing (current, _)
          when Review_id.equal review.id current.id && current_review t review ->
          pending.phase <- Committing review;
          pending.changed ();
          Some pending
        | Deciding | Reviewing _ | Committing _ -> None))
  in
  match pending with
  | None -> Effect.Ignore
  | Some pending ->
    let still_current () = current_quit t pending && current_review t review in
    let%bind result = commit ~still_current in
    let%bind failure =
      Effect.of_thunk (fun () ->
        if not (current_quit t pending)
        then None
        else if not (current_review t review)
        then (
          settle_quit t Keep_open;
          None)
        else (
          match result with
          | Ok admitted when admitted () ->
            settle_quit t Allow;
            None
          | Ok _ -> Some Desktop_quit.draft_changed
          | Error message -> Some message))
    in
    (match failure with
     | None -> Effect.Ignore
     | Some message ->
       let%bind details = refresh () in
       Effect.of_thunk (fun () ->
         if current_quit t pending
         then
           if still_current ()
           then (
             pending.phase <- Reviewing (make_review review.window details, Some message);
             pending.changed ())
           else settle_quit t Keep_open))
;;

let request_quit t ~prepare ~reveal ~review ~finish ~changed =
  Effect.Expert.of_fun ~f:(fun ~callback ->
    match t.quit with
    | Some _ -> callback Gpuio.Window.Close_decision.Keep_open
    | None ->
      let pending = { phase = Deciding; complete = callback; changed } in
      t.quit <- Some pending;
      let open Effect.Let_syntax in
      let show () =
        let%bind revealed = reveal () in
        match t.window with
        | Some window when revealed && current_quit t pending ->
          let%bind details = review () in
          Effect.of_thunk (fun () ->
            if current_quit t pending
            then
              if is_current t window && not (App.Window.is_closed window)
              then (
                pending.phase <- Reviewing (make_review window details, None);
                changed ())
              else settle_quit t Keep_open)
        | Some _ | None ->
          Effect.of_thunk (fun () ->
            if current_quit t pending then settle_quit t Keep_open)
      in
      let decide =
        let%bind needed = prepare () in
        if not (current_quit t pending)
        then Effect.Ignore
        else if needed
        then show ()
        else (
          let%bind needed = finish () in
          if not (current_quit t pending)
          then Effect.Ignore
          else if needed
          then show ()
          else
            Effect.of_thunk (fun () -> if current_quit t pending then settle_quit t Allow))
      in
      Effect.Expert.handle decide)
;;

let close_window t reason =
  Effect.of_thunk (fun () ->
    match (reason : Gpuio.Window.Close_reason.t) with
    | Application_quit -> Gpuio.Window.Close_decision.Allow
    | _ ->
      (match Option.map t.quit ~f:(fun pending -> pending.phase) with
       | Some (Committing _) -> Keep_open
       | None | Some (Deciding | Reviewing _) ->
         settle_quit t Keep_open;
         Allow))
;;
