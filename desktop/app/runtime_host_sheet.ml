open! Core
open Gpuio
open Ochat_desktop_ui
module Hosts = Desktop_hosts
module Input = Gpuio_eio.Text_input
module Theme = Desktop_theme
module P = Hosts.P
module Profile = Hosts.Profile
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn

let field label view =
  View.column
    ~style:(style [ Gap (px 7.); Min_width (px 0.) ])
    [ Theme.text ~size:13. ~weight:600 label; view ]
;;

let config ~read_only ~label ~placeholder ~auto_focus ~submit_on_enter =
  Text_input.Config.create
    ~mode:Single_line
    ~label
    ~read_only
    ~placeholder
    ~auto_focus
    ~submit_on_enter
    ()
  |> Or_error.ok_exn
;;

let read input f =
  let open Effect.Let_syntax in
  let%bind current = Input.command input Text_input.Command.Read_snapshot in
  match current with
  | Ok snapshot when Option.is_none (Text_input.Snapshot.composition snapshot) ->
    f (Text_input.Snapshot.text snapshot)
  | _ -> Effect.Ignore
;;

let editors hosts window graph =
  let open Cont.Let_syntax in
  let forms =
    let%arr _revision = Hosts.changes hosts in
    match Hosts.modal hosts with
    | Some modal
      when match Hosts.step modal with
           | Enter_endpoint -> true
           | _ -> false -> Map.singleton (module Int) (Hosts.modal_id modal) modal
    | _ -> Map.empty (module Int)
  in
  Cont.assoc
    (module Int)
    forms
    ~f:(fun _id modal graph ->
      let busy =
        let%arr modal = modal
        and _revision = Hosts.changes hosts in
        Hosts.working modal
      in
      let field_config ~label ~placeholder ~auto_focus ~submit_on_enter =
        let%arr read_only = busy in
        config ~read_only ~label ~placeholder ~auto_focus ~submit_on_enter
      in
      let name =
        Input.create
          window
          ~config:
            (field_config
               ~label:"Profile name"
               ~placeholder:"e.g. Build host"
               ~auto_focus:true
               ~submit_on_enter:false)
          graph
      in
      let on_submit =
        let%arr name = name
        and modal = modal
        and _revision = Hosts.changes hosts in
        let step_revision = Hosts.step_revision modal in
        fun submitted ->
          read name (fun name ->
            Hosts.check_endpoint
              hosts
              modal
              ~step_revision
              ~name
              ~endpoint:(Text_input.Submission.text submitted))
      in
      let endpoint =
        Input.create
          window
          ~config:
            (field_config
               ~label:"Daemon endpoint"
               ~placeholder:"https://…"
               ~auto_focus:false
               ~submit_on_enter:true)
          ~on_submit
          graph
      in
      let%arr name = name
      and endpoint = endpoint in
      name, endpoint)
    graph
;;

let facts items =
  View.column
    ~style:
      (style
         [ Padding (px 11.)
         ; Gap (px 9.)
         ; Radius 8.
         ; Border_width 1.
         ; Border_color (Color.rgb_exn 0x3b414f)
         ; Background (Background.solid (Color.rgb_exn 0x1c222d))
         ])
    (List.map items ~f:(fun (label, value) ->
       View.row
         ~style:(style [ Gap (px 7.); Align_items Start; Min_width (px 0.) ])
         [ View.column
             ~style:(style [ Width (Length.percent_exn 40.); Shrink 0. ])
             [ Theme.text ~size:11. ~tone:Muted label ]
         ; View.column
             ~style:(style [ Grow 1.; Min_width (px 0.) ])
             [ Theme.text ~size:12. value ]
         ]))
;;

let account_id (account : Profile.Account.t) =
  P.Id.Principal.to_string account.principal ^ " · " ^ account.authentication_kind
;;

let changed_facts = function
  | Profile.Server_changed { expected; received } ->
    [ "Expected identity", P.Id.Server.to_string expected
    ; "Received identity", P.Id.Server.to_string received
    ]
  | Account_changed { expected; received } ->
    [ "Expected account", account_id expected; "Received account", account_id received ]
;;

let hint text = Theme.text ~size:14. ~tone:Secondary text

let entry hosts window modal ~step_revision ~compact fields =
  let input = function
    | None -> []
    | Some (name, endpoint) ->
      let style = New_session.input_style ~compact in
      let draft = Hosts.draft_fields modal in
      [ field
          "Profile name"
          (Input.view name ~style ?initial_text:(Option.map draft ~f:fst))
      ; field
          "Daemon endpoint"
          (Input.view endpoint ~style ?initial_text:(Option.map draft ~f:snd))
      ]
  in
  let choose =
    Theme.button
      ~compact
      ~enabled:(not (Hosts.working modal))
      ~label:"Choose file…"
      ~on_press:(fun () -> Hosts.choose_credential hosts modal window ~step_revision)
      ()
  in
  let credential =
    match Hosts.credential_file modal with
    | None -> [ hint "No file selected"; choose ]
    | Some name ->
      [ hint name
      ; choose
      ; Theme.button
          ~compact
          ~kind:Quiet
          ~enabled:(not (Hosts.working modal))
          ~label:"Remove file"
          ~on_press:(fun () -> Hosts.clear_credential hosts modal ~step_revision)
          ()
      ]
  in
  input fields
  @ [ field
        "Daemon credential file (optional)"
        (View.row
           ~style:(style [ Align_items Center; Gap (px 8.); Wrap Wrap ])
           credential)
    ; hint
        "Use HTTPS for a remote connection, a literal loopback address for local HTTP, \
         or a Unix socket."
    ]
;;

let render hosts window modal ~layout ~resources fields =
  let compact = Workbench.Layout.compact layout in
  let width = Float.clamp_exn (Workbench.Layout.width layout -. 26.) ~min:1. ~max:455. in
  let revision = Hosts.step_revision modal in
  let confirm () = Hosts.confirm hosts modal ~step_revision:revision in
  let title, standard, icon, cancel_label, confirm_label, confirm, destructive, body =
    match Hosts.step modal with
    | Enter_endpoint ->
      let check () =
        Option.value_map fields ~default:Effect.Ignore ~f:(fun (name, endpoint) ->
          read name (fun name ->
            read endpoint (fun endpoint ->
              Hosts.check_endpoint hosts modal ~step_revision:revision ~name ~endpoint)))
      in
      ( "Pair runtime"
      , true
      , Resources.Icon.Link
      , "Cancel"
      , "Review pairing"
      , check
      , false
      , entry hosts window modal ~step_revision:revision ~compact fields )
    | Review_change (_, mismatch) ->
      ( "Review connection"
      , false
      , Shield_alert
      , "Close"
      , "Review pairing"
      , confirm
      , false
      , [ hint
            "The last connection presented a different host identity or authenticated \
             account."
        ; facts (changed_facts mismatch)
        ] )
    | Review { proposed; previous; descriptor } ->
      let authority = Profile.Authority.of_initialize proposed in
      let name = Profile.Descriptor.name descriptor in
      let old =
        Option.value_map previous ~default:[] ~f:(fun profile ->
          let authority = Profile.authority profile in
          [ "Previously paired identity", P.Id.Server.to_string authority.server
          ; "Previously paired account", account_id authority.account
          ])
      in
      let edit =
        Option.value_map
          previous
          ~default:
            [ View.row
                [ Theme.button
                    ~kind:Quiet
                    ~compact
                    ~enabled:(not (Hosts.working modal))
                    ~label:"Edit connection"
                    ~on_press:(fun () ->
                      Hosts.edit_pairing hosts modal ~step_revision:revision)
                    ()
                ]
            ]
          ~f:(fun _ -> [])
      in
      ( "Pair " ^ name
      , false
      , Link
      , "Cancel"
      , "Confirm pairing"
      , confirm
      , false
      , [ hint
            "Confirm this named runtime using its expected identity and authenticated \
             account."
        ; facts
            ([ "Endpoint", Profile.Descriptor.description descriptor
             ; "Expected identity", P.Id.Server.to_string authority.server
             ; "Authenticated account", account_id authority.account
             ]
             @ old)
        ]
        @ edit )
    | Forget profile ->
      ( "Forget " ^ Profile.name profile ^ "?"
      , false
      , Unplug
      , "Cancel"
      , "Forget profile"
      , confirm
      , true
      , [ hint
            ("Remove "
             ^ Profile.name profile
             ^ " from Runtime hosts on this Mac. Agent work on the runtime continues.")
        ] )
  in
  let status =
    match Hosts.error modal, Hosts.working modal with
    | Some error, _ -> [ Theme.text ~size:12. ~tone:Attention error ]
    | None, true -> [ hint "Verifying runtime…" ]
    | None, false -> []
  in
  let leading =
    View.row
      ~style:
        (style
           [ Width (px 37.)
           ; Height (px 37.)
           ; Shrink 0.
           ; Align_items Center
           ; Justify_content Center
           ; Radius 11.
           ; Border_width 1.
           ; Border_color (Color.rgb_exn (if destructive then 0x71474e else 0x45666a))
           ; Background
               (Background.solid
                  (Color.rgb_exn (if destructive then 0x3c282e else 0x283c40)))
           ])
      [ Resources.icon
          resources
          icon
          ~size:22.
          ~color:(if destructive then Theme.color Danger else Color.rgb_exn 0xa8e3d8)
          ()
      ]
  in
  Confirmation_sheet.create_with_content
    ~key:(key (Printf.sprintf "runtime-sheet-%d-%s" (Hosts.modal_id modal) confirm_label))
    ~title
    ~standard
    ~appearance:Host_access
    ~leading
    ~width
    ~content:(View.column ~style:(style [ Gap (px 13.) ]) (body @ status))
    ~cancel_label
    ~cancel:(fun () -> Hosts.cancel hosts modal)
    ~confirm_label
    ~confirm
    ~confirm_enabled:(not (Hosts.working modal))
    ~destructive
    ~compact
    ()
;;

let overlay hosts ~window graph =
  let inputs = editors hosts window graph in
  let open Cont.Let_syntax in
  let%arr _revision = Hosts.changes hosts
  and inputs = inputs in
  fun ~layout ~resources ->
    Option.map (Hosts.modal hosts) ~f:(fun modal ->
      render
        hosts
        window
        modal
        ~layout
        ~resources
        (Map.find inputs (Hosts.modal_id modal)))
;;
