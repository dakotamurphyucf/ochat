open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Authority = Library_service.Scope
module Browser = Library_browser

type section =
  | Recent
  | Collections
[@@deriving equal]

type t =
  { browser : Browser.t
  ; mutable collapsed : section list
  ; mutable selection : (Library_hosts.selection * Gpuio_eio.Scope.t) option
  ; mutable collection :
      (Library_hosts.selection * Authority.t * P.Id.Collection.t) option
  }

let create () =
  { browser = Browser.create_sidebar ()
  ; collapsed = []
  ; selection = None
  ; collection = None
  }
;;

let browser t = t.browser
let expanded t section = not (List.mem t.collapsed section ~equal:equal_section)

let toggle t section =
  if expanded t section
  then t.collapsed <- section :: t.collapsed
  else
    t.collapsed
    <- List.filter t.collapsed ~f:(fun item -> not (equal_section item section))
;;

let clear t =
  Browser.clear t.browser;
  t.selection <- None
;;

let mount t ~app_scope ~selection ~authority ~changed =
  let label, local =
    match selection with
    | Library_hosts.This_mac -> "This Mac", true
    | Named profile -> Library_hosts.Profile.name profile, false
  in
  t.selection <- Some (selection, app_scope);
  Browser.select_host
    t.browser
    ~app_scope
    ~label
    ~local
    ~legacy_labels:None
    ~authority:(fun ~current -> Authority.restrict authority ~current)
    ~changed
;;

let selection t =
  Option.bind (Browser.verified_host t.browser) ~f:(fun _ ->
    Option.map t.selection ~f:fst)
;;

let select_collection t ~authority id ~navigate =
  Bonsai.Effect.of_thunk (fun () ->
    let current () =
      Authority.is_verified authority
      && Option.exists (Browser.authority t.browser) ~f:(phys_equal authority)
    in
    match t.selection with
    | Some (selection, app_scope) when current () ->
      let on_result = function
        | Ok (Ok ()) when current () ->
          t.collection <- Some (selection, authority, id);
          navigate Workbench.Route.Library
        | _ -> Bonsai.Effect.Ignore
      in
      ignore
        (Gpuio_eio.Scope.start
           app_scope
           ~f:(fun () -> Authority.check authority)
           ~on_result)
    | _ -> ())
;;

let take_collection t =
  let result = t.collection in
  t.collection <- None;
  result
;;

let cancel_collection t = t.collection <- None
