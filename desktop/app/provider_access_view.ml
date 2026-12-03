open! Core
open Gpuio
open Ochat_desktop_ui
module Provider = Provider_window
module Dto = Provider.Dto
module Theme = Desktop_theme

let px = Length.px_exn
let pct = Length.percent_exn
let key = Key.of_string_exn
let style = Style.create_exn
let description value = Theme.text ~size:14. ~tone:Secondary value
let quiet value = Theme.text ~size:12. ~tone:Muted value

let readiness = function
  | Dto.Status_result.Configured -> "Signed in", Theme.Accent
  | Missing -> "Sign-in required", Attention
  | Disabled -> "Disabled", Muted
  | Renewal_required -> "Renewal required", Attention
  | Renewal_uncertain -> "Renewal uncertain", Attention
  | Secret_unavailable -> "Credential unavailable", Attention
  | Store_unavailable -> "Provider store unavailable", Attention
;;

let status text tone =
  let accessibility = Accessibility.create ~role:Status () |> Or_error.ok_exn in
  View.with_accessibility (Theme.text ~size:13. ~weight:600 ~tone text) accessibility
  |> Or_error.ok_exn
;;

let profile_name row = Dto.Profile_id.to_string row.Dto.Status_result.profile

let is_default (view : Provider.view) (row : Dto.Status_result.profile) =
  Option.exists
    (Option.bind view.status ~f:(fun status -> status.selection))
    ~f:(fun current -> Dto.Profile_id.equal current.profile row.profile)
;;

let access (view : Provider.view) f =
  Option.exists (Option.bind view.profile ~f:(fun row -> row.access)) ~f
;;

let configured (view : Provider.view) =
  Option.exists view.profile ~f:(fun row ->
    Dto.Status_result.equal_availability row.availability Configured)
;;

let card provider ~compact ~fallback =
  match Provider.view provider with
  | None -> [ description fallback ]
  | Some view ->
    let summary =
      let open Option.Let_syntax in
      let%bind status = view.status in
      match status.selection with
      | None -> List.hd status.profiles
      | Some default ->
        List.find status.profiles ~f:(fun row ->
          Dto.Profile_id.equal row.profile default.profile)
    in
    let details =
      match summary, view.status with
      | Some row, _ ->
        let label, tone = readiness row.availability in
        [ View.row
            ~style:(style [ Gap (px 8.); Wrap Wrap; Align_items Center ])
            ([ Theme.text ~size:13. ~weight:600 (profile_name row); status label tone ]
             @ if is_default view row then [ quiet "Default for this host" ] else [])
        ]
      | None, Some { setup_required = true; _ } ->
        [ description "Provider access needs setup on this runtime." ]
      | None, _ ->
        if view.busy
        then [ description "Checking provider status…" ]
        else
          [ description
              "Provider status unavailable. Verify host access to read profiles."
          ; quiet fallback
          ]
    in
    let button =
      Theme.button
        ~key:(key "manage-provider")
        ~compact
        ~label:"Manage provider"
        ~on_press:(fun () -> Provider.act provider view Manage)
        ~enabled:(not view.busy)
        ()
    in
    let button =
      match view.restore_focus with
      | Some generation when not view.busy ->
        View.focus_scope
          ~key:(key ("provider-restore-focus-" ^ Int.to_string generation))
          ~config:(Focus_scope.create ~auto_focus:true ())
          [ button ]
      | Some _ | None -> button
    in
    details @ [ quiet ("Provider credentials stay on " ^ view.host ^ "."); button ]
;;

let field title child =
  View.column
    ~style:(style [ Gap (px 6.); Min_width (px 0.) ])
    [ Theme.text ~size:14. ~weight:600 title; child ]
;;

let chooser ~compact ~label ~options ~selected ~on_select =
  let id name = Choice.Id.of_string name |> Or_error.ok_exn in
  let choices =
    List.map options ~f:(fun (value, name) ->
      Choice.create ~id:(id value) ~label:name () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let config =
    Choice.Config.create ~label ~options:choices ~selected:(Option.map selected ~f:id) ()
    |> Or_error.ok_exn
  in
  let palette = Color.rgb_exn in
  let base =
    style
      [ Background (Background.solid (palette 0x202430))
      ; Border_width 1.
      ; Border_color Theme.line
      ; Radius 8.
      ; Min_height (px (if compact then 44. else 34.))
      ; Width (pct 100.)
      ]
  in
  let control =
    Style.with_state_exn base Focused [ Border_color Theme.focus; Border_width 2. ]
  in
  View.select
    ~key:(key label)
    ~style:control
    ~config
    ~on_select:(fun choice -> on_select (Choice.Id.to_string choice))
    ()
;;

let notice (view : Provider.view) =
  Option.to_list (Option.map view.notice ~f:(fun text -> status text Attention))
;;

let mode_name = function
  | Dto.Login_mode.Browser -> "Browser"
  | Device -> "Device code"
;;

let boxed card =
  View.column
    ~style:
      (style
         [ Padding (px 11.)
         ; Gap (px 8.)
         ; Radius 8.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (Background.solid (Color.rgb_exn 0x1c222d))
         ])
    card
;;

let profile_fields provider view ~compact =
  let act = Provider.act provider view in
  let profiles =
    Option.value_map view.Provider.status ~default:[] ~f:(fun status -> status.profiles)
  in
  let selected = Option.map view.profile ~f:profile_name in
  let chooser =
    chooser
      ~compact
      ~label:"Provider profile"
      ~options:
        (List.map profiles ~f:(fun profile ->
           let name = profile_name profile in
           name, name))
      ~selected
      ~on_select:(fun value ->
        match Dto.Profile_id.of_string value with
        | Ok profile -> act (Choose_profile profile)
        | Error _ -> Bonsai.Effect.Ignore)
  in
  let fields =
    Option.value_map view.profile ~default:[] ~f:(fun row ->
      let label, tone = readiness row.availability in
      let default = is_default view row in
      let selectable =
        configured view
        && access view (fun access -> access.select)
        && (not (view.busy || view.unresolved))
        && Option.exists view.status ~f:(fun status -> Option.is_some status.selection)
      in
      let button =
        if default
        then []
        else
          [ Theme.button
              ~compact
              ~label:"Set as default"
              ~on_press:(fun () -> act Default)
              ~enabled:selectable
              ()
          ]
      in
      [ field "Provider profile" chooser
      ; boxed
          [ View.row
              ~style:(style [ Gap (px 8.); Wrap Wrap; Align_items Center ])
              (status label tone :: List.map (Option.to_list row.account) ~f:quiet)
          ; View.row
              ~style:
                (style
                   [ Gap (px 8.)
                   ; Wrap Wrap
                   ; Align_items Center
                   ; Justify_content Space_between
                   ])
              (description
                 (if default
                  then "Current host default"
                  else "Available to select for this host")
               :: button)
          ]
      ])
  in
  [ description ("Manage sign-in and the default provider profile on " ^ view.host ^ ".")
  ]
  @ (match view.status with
     | Some { setup_required = true; _ } ->
       [ description "Set up provider access on this runtime before signing in." ]
     | Some { profiles = []; _ } ->
       [ description "This account cannot view a provider profile." ]
     | None when view.busy -> [ description "Checking provider status…" ]
     | None ->
       [ description "Provider status unavailable. Verify host access to read profiles." ]
     | Some _ ->
       fields
       @ [ quiet "See Conversation Details for effective settings and the next request." ]
       @
       if
         access view (fun access ->
           access.logout || access.select || not (List.is_empty view.modes))
       then []
       else [ quiet "This account can view status. Changes require provider management." ])
  @ (if view.other_pending
     then
       [ quiet
           "A sign-in for this profile is pending. Check status before another change."
       ]
     else [])
  @ notice view
;;

let method_fields provider view ~compact mode =
  let modes =
    List.map view.Provider.modes ~f:(fun mode -> mode_name mode, mode_name mode)
  in
  let method_select =
    chooser
      ~compact
      ~label:"Authorization method"
      ~options:modes
      ~selected:(Some (mode_name mode))
      ~on_select:(fun selected ->
        match
          List.find view.modes ~f:(fun mode -> String.equal selected (mode_name mode))
        with
        | Some mode -> Provider.act provider view (Choose_mode mode)
        | None -> Bonsai.Effect.Ignore)
  in
  [ description ("The runtime on " ^ view.host ^ " starts authorization for this profile.")
  ; field "Authorization method" method_select
  ]
  @ notice view
;;

let waiting_fields resources view flow mode challenge =
  let challenge_row icon children =
    boxed
      [ View.row
          ~style:(style [ Gap (px 10.); Align_items Start ])
          [ Resources.icon resources icon ~size:19. ~color:(Theme.color Accent) ()
          ; View.column
              ~style:(style [ Gap (px 5.); Grow 1.; Min_width (px 0.) ])
              children
          ]
      ]
  in
  let device =
    Option.bind challenge ~f:(fun challenge ->
      Dto.Private_challenge.with_device_prompt
        challenge
        ~f:(fun ~verification_uri ~user_code ->
          boxed
            [ description (Uri.to_string verification_uri)
            ; Theme.text ~size:18. ~weight:680 user_code
            ; quiet
                ("Expires " ^ Provider.P.Timestamp.to_string flow.Dto.Flow_ref.expires_at)
            ]))
  in
  [ description (mode_name mode ^ " sign-in is pending on " ^ view.Provider.host ^ ".") ]
  @ (match mode, challenge with
     | Dto.Login_mode.Browser, Some _ ->
       [ challenge_row
           Arrow_right
           [ description "Continue in your browser to authorize this runtime." ]
       ]
     | Device, Some _ -> Option.to_list device
     | _, None ->
       [ boxed [ description "The authorization prompt is currently unavailable." ] ])
  @ notice view
;;

let overlay provider ~layout ~resources =
  let compact = Workbench.Layout.compact layout in
  if Provider.dialog provider
  then
    Option.map (Provider.view provider) ~f:(fun (view : Provider.view) ->
      let act = Provider.act provider view in
      let active = not (view.busy || view.unresolved || view.other_pending) in
      let title, fields, back, confirm_label, action, enabled, destructive =
        match view.phase with
        | Profiles ->
          let label, action, enabled =
            if view.unresolved || view.other_pending || Option.is_none view.status
            then "Check status", Provider.Refresh, not view.busy
            else if configured view
            then
              "Sign out…", Sign_out, active && access view (fun access -> access.logout)
            else "Sign in on host", Sign_in, active && not (List.is_empty view.modes)
          in
          ( "Provider access"
          , profile_fields provider view ~compact
          , "Done"
          , label
          , action
          , enabled
          , false )
        | Method mode ->
          ( "Sign in on host"
          , method_fields provider view ~compact mode
          , "Cancel"
          , "Begin sign-in"
          , Begin
          , active
          , false )
        | Confirm_logout ->
          let profile =
            Option.value_map view.profile ~default:"this profile" ~f:profile_name
          in
          ( "Sign out on host?"
          , [ description
                ("Future requests using "
                 ^ profile
                 ^ " on "
                 ^ view.host
                 ^ " will need a new sign-in.")
            ]
            @ notice view
          , "Cancel"
          , "Sign out on host"
          , Logout
          , active
          , true )
        | Waiting (mode, flow, challenge) ->
          let label, action, enabled =
            match mode with
            | Browser ->
              ( "Open sign-in page"
              , Provider.Open_browser
              , active && Option.is_some challenge )
            | Device -> "Check status", Refresh, not view.busy
          in
          ( "Waiting for authorization"
          , waiting_fields resources view flow mode challenge
          , (if access view (fun access -> access.cancel)
             then "Cancel sign-in"
             else "Done")
          , label
          , action
          , enabled
          , false )
      in
      let heading =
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
               ; Border_color (Color.rgb_exn 0x45666a)
               ; Background (Background.solid (Color.rgb_exn 0x283c40))
               ])
          [ Resources.icon
              resources
              Key_round
              ~size:22.
              ~color:(Color.rgb_exn 0xa8e3d8)
              ()
          ]
      in
      let width =
        Float.clamp_exn (Workbench.Layout.width layout -. 26.) ~min:1. ~max:455.
      in
      Confirmation_sheet.create_with_content
        ~key:(key title)
        ~title
        ~width
        ~standard:(not destructive)
        ~appearance:Host_access
        ~leading:heading
        ~content:(View.column ~style:(style [ Gap (px 13.) ]) fields)
        ~cancel_label:back
        ~cancel:(fun () -> act Back)
        ~confirm_label
        ~confirm:(fun () -> act action)
        ~confirm_enabled:enabled
        ~destructive
        ~compact
        ())
  else None
;;
