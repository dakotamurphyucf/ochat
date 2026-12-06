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

let display_name = function
  | This_mac -> "This Mac"
  | Named profile -> Profile.name profile
;;

type t =
  { env : Eio_unix.Stdenv.base
  ; store : (Profiles.t, P.Error.t) Result.t
  ; mutable selected : selection option
  ; mutable reselect : bool
  ; mutable rows : Profile.t list
  ; mutable request : unit ref
  }

let create ?(home = Sys.getenv "HOME") ~env () =
  { env
  ; store = Profiles.create ~home
  ; selected = None
  ; reselect = false
  ; rows = []
  ; request = ref ()
  }
;;

let profiles t = t.rows
let selection t = Option.value t.selected ~default:This_mac
let has_explicit_selection t = Option.is_some t.selected

let use t selection =
  t.request <- ref ();
  t.selected <- Some selection;
  t.reselect <- false
;;

let use_overview t =
  t.request <- ref ();
  t.selected <- None;
  t.reselect <- false
;;

let selected_approval t profile =
  match selection t with
  | This_mac -> false
  | Named current ->
    (match Profile.same_approval current profile with
     | Ok equal -> equal
     | Error _ -> false)
;;

let retire t profile ~replacement =
  if selected_approval t profile
  then (
    t.request <- ref ();
    t.reselect <- true;
    let name = Profile.name profile in
    let remaining =
      List.filter t.rows ~f:(fun current ->
        not (String.equal name (Profile.name current)))
    in
    t.rows <- Option.to_list replacement @ remaining)
;;

let needs_reselection t = t.reselect

let refresh t ~scope ~current ~changed ~retired ~unavailable =
  let request = ref () in
  t.request <- request;
  let f () =
    Delivery.reconcile
      t.store
      ~env:t.env
      ~allowed:(fun () -> current () && phys_equal request t.request)
      ~apply:(fun result ->
        match result with
        | Error error ->
          t.rows <- [];
          (match selection t with
           | This_mac -> ()
           | Named _ -> unavailable error);
          changed ()
        | Ok profiles ->
          t.rows <- profiles;
          (match selection t with
           | This_mac -> ()
           | Named original ->
             (match Delivery.resolve profiles ~still_current:true original with
              | Current canonical -> t.selected <- Some (Named canonical)
              | Retired -> ()
              | Replaced _ | Forgotten ->
                t.reselect <- true;
                retired ()));
          changed ())
  in
  match Scope.start scope ~f ~on_result:(fun _ -> Effect.Ignore) with
  | Ok _ -> ()
  | Error _ ->
    t.rows <- [];
    (match selection t with
     | This_mac -> ()
     | Named _ ->
       unavailable
         (P.Error.create Interrupted ~message:"The app is closing." ~retryable:false ()));
    changed ()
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
        ~features:Library_service.features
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

let selector t ~appearance ~all_hosts ~showing_all ~select =
  let open Gpuio in
  let id name = Choice.Id.of_string name |> Or_error.ok_exn in
  let local = id "embedded" in
  let all = id "all-hosts" in
  let named name =
    let digest = Digestif.SHA256.(to_hex (digest_string name)) in
    id ("named:" ^ digest)
  in
  let item id label activate =
    Result.ok (Choice.create ~id ~label ())
    |> Option.map ~f:(fun choice -> choice, activate)
  in
  let items =
    List.filter_opt
      [ Option.bind all_hosts ~f:(item all "All hosts")
      ; item local "This Mac" (fun () -> select This_mac)
      ]
    @ List.filter_map t.rows ~f:(fun profile ->
      let name = Profile.name profile in
      item (named name) name (fun () -> select (Named profile)))
  in
  let options = List.map items ~f:fst |> Choice.Collection.create |> Or_error.ok_exn in
  let selected =
    if showing_all && Option.is_some all_hosts
    then Some all
    else (
      match selection t with
      | This_mac -> Some local
      | Named profile ->
        let id = named (Profile.name profile) in
        Option.some_if
          ((not t.reselect)
           && Option.is_some (Choice.Collection.find options id)
           && List.exists t.rows ~f:(fun row ->
             Result.equal
               Bool.equal
               (fun _ _ -> false)
               (Profile.same_approval profile row)
               (Ok true)))
          id)
  in
  let style =
    Style.create_exn
      [ Min_height (Length.px_exn 34.)
      ; Min_width (Length.px_exn 118.)
      ; Padding_left (Length.px_exn 9.)
      ; Padding_right (Length.px_exn 9.)
      ; Radius 7.
      ; Border_width 1.
      ; Border_color (Library_appearance.line appearance ~normal:Desktop_theme.line)
      ; Background (Background.solid Desktop_theme.panel)
      ; Foreground (Desktop_theme.color Primary)
      ]
    |> fun style ->
    if appearance.Library_appearance.increase_contrast
    then
      Style.with_state_exn
        style
        Focused
        [ Border_color (Library_appearance.focus appearance) ]
    else style
  in
  View.select
    ~key:(Key.of_string_exn "library-runtime")
    ~style
    ~config:
      (Choice.Config.create ~label:"Runtime host" ~options ~selected () |> Or_error.ok_exn)
    ~on_select:(fun id ->
      match
        List.find_map items ~f:(fun (choice, activate) ->
          Option.some_if (Choice.Id.equal (Choice.id choice) id) activate)
      with
      | Some activate -> activate ()
      | None -> Effect.Ignore)
    ()
;;
