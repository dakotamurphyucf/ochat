open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Profile = Ochat_desktop_hosts.Runtime_profile
module Profiles = Ochat_desktop_hosts.Runtime_profiles
module Delivery = Ochat_desktop_hosts.Profile_delivery
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect

type selection =
  | This_mac
  | Named of Profile.t

type t =
  { env : Eio_unix.Stdenv.base
  ; store : (Profiles.t, P.Error.t) Result.t
  ; mutable selected : selection
  ; mutable rows : Profile.t list
  ; mutable request : unit ref
  }

let create ~env =
  { env
  ; store = Profiles.create ~home:(Sys.getenv "HOME")
  ; selected = This_mac
  ; rows = []
  ; request = ref ()
  }
;;

let profiles t = t.rows
let selection t = t.selected
let use t selection = t.selected <- selection

let refresh t ~scope ~current ~changed ~retired =
  let request = ref () in
  t.request <- request;
  let f () =
    Delivery.reconcile
      t.store
      ~env:t.env
      ~allowed:(fun () -> current () && phys_equal request t.request)
      ~apply:(fun result ->
        match result with
        | Error _ ->
          t.rows <- [];
          (match t.selected with
           | This_mac -> ()
           | Named _ -> retired ());
          changed ()
        | Ok profiles ->
          t.rows <- profiles;
          (match t.selected with
           | This_mac -> ()
           | Named original ->
             (match Delivery.resolve profiles ~still_current:true original with
              | Current canonical -> t.selected <- Named canonical
              | Retired | Replaced _ | Forgotten -> retired ()));
          changed ())
  in
  Scope.start scope ~f ~on_result:(fun _ -> Effect.Ignore) |> ignore
;;

let authority t profile ~current =
  let identity = Profile.authority profile in
  let revoked () =
    P.Error.create
      Permission_denied
      ~message:"This named runtime needs a current approved pairing."
      ~retryable:false
      ()
  in
  let with_store f = Result.bind t.store ~f in
  let with_approval apply =
    with_store (fun store ->
      Profiles.with_snapshot store ~env:t.env (fun profiles ->
        match Delivery.resolve profiles ~still_current:(current ()) profile with
        | Current _ ->
          apply ();
          Ok ()
        | Retired | Replaced _ | Forgotten -> Error (revoked ()))
      |> Result.join)
  in
  let connect ~sw =
    let open Result.Let_syntax in
    let recheck () =
      if current ()
      then with_store (fun store -> Profiles.check_current store ~env:t.env profile)
      else Error (revoked ())
    in
    let%bind verified =
      Profile.connect
        profile
        ~sw
        ~env:t.env
        ~still_current:current
        ~recheck
        ~notification_capacity:32
        ~features:[ P.History_budget.feature ]
        ()
    in
    match verified with
    | Verified { connection; initialized = _ } -> Ok connection
    | Mismatch _ -> Error (revoked ())
  in
  Library_service.Scope.create
    ~server_id:identity.server
    ~principal_id:identity.account.principal
    ~authentication_kind:identity.account.authentication_kind
    ~approval:(Named profile)
    ~current
    ~with_approval
    ~connect
;;

let selector t ~select =
  let open Gpuio in
  let id name = Choice.Id.of_string name |> Or_error.ok_exn in
  let local = id "embedded" in
  let named name = id ("named:" ^ name) in
  let items =
    (local, ("This Mac", This_mac))
    :: List.map t.rows ~f:(fun profile ->
      let name = Profile.name profile in
      named name, (name, Named profile))
  in
  let options =
    List.map items ~f:(fun (id, (label, _)) ->
      Choice.create ~id ~label () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let selected =
    match t.selected with
    | This_mac -> Some local
    | Named profile ->
      Option.some_if
        (List.exists t.rows ~f:(fun row ->
           Result.equal
             Bool.equal
             (fun _ _ -> false)
             (Profile.same_approval profile row)
             (Ok true)))
        (named (Profile.name profile))
  in
  let style =
    Style.create_exn
      [ Min_height (Length.px_exn 34.)
      ; Min_width (Length.px_exn 118.)
      ; Padding_left (Length.px_exn 9.)
      ; Padding_right (Length.px_exn 9.)
      ; Radius 7.
      ; Border_width 1.
      ; Border_color Desktop_theme.line
      ; Background (Background.solid Desktop_theme.panel)
      ; Foreground (Desktop_theme.color Primary)
      ]
  in
  View.select
    ~key:(Key.of_string_exn "library-runtime")
    ~style
    ~config:
      (Choice.Config.create ~label:"Runtime host" ~options ~selected () |> Or_error.ok_exn)
    ~on_select:(fun id ->
      match List.Assoc.find items id ~equal:Choice.Id.equal with
      | Some (_, selection) -> select selection
      | None -> Effect.Ignore)
    ()
;;
