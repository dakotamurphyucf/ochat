open! Core
open Gpuio
open Ochat_desktop_ui
module Model = Desktop_prompt_upgrade
module Mounted = Desktop_conversation
module P = Agent_protocol
module Theme = Desktop_theme
module Details = Ochat_desktop_conversation.Conversation_details

let key = Key.of_string_exn
let px = Length.px_exn
let style = Style.create_exn
let text = Theme.text

let revision label revision =
  let exact = P.Id.Prompt_revision.to_string revision in
  let visible = Theme.mono ~size:12. ~tone:Accent (Details.fingerprint revision) in
  let accessibility =
    Accessibility.create ~role:Group ~label:(label ^ " " ^ exact) () |> Or_error.ok_exn
  in
  View.with_accessibility
    (View.row
       ~style:(style [ Gap (px 8.); Justify_content Space_between; Align_items Center ])
       [ text ~size:12. ~tone:Secondary label; visible ])
    accessibility
  |> Or_error.ok_exn
;;

let row mounted =
  Option.map (Mounted.prompt_upgrade mounted) ~f:(fun row ->
    let review ~enabled ~label =
      Theme.button
        ~key:(key "review-prompt-upgrade")
        ~compact:true
        ~enabled
        ~label
        ~on_press:(fun () -> Mounted.review_prompt_upgrade mounted)
        ()
    in
    let content =
      match row with
      | Model.Target (target, eligibility) ->
        let enabled =
          match eligibility with
          | `Review -> true
          | `Stop | `Unavailable -> false
        in
        [ revision "Catalog target" target
        ; review ~enabled ~label:"Review prompt upgrade"
        ]
        @
          (match eligibility with
          | `Review -> []
          | `Stop ->
            [ text ~size:12. ~tone:Muted "Stop the session to review this upgrade." ]
          | `Unavailable ->
            [ text
                ~size:12.
                ~tone:Muted
                "A writable attachment with session ownership is required."
            ])
      | Check_receipt -> [ review ~enabled:true ~label:"Check upgrade receipt" ]
      | Awaiting_readback ->
        [ text ~size:12. ~tone:Muted "Waiting for the updated prompt pin…" ]
      | Upgraded ->
        [ text ~size:12. ~tone:Success "Upgrade committed. History preserved." ]
    in
    ( key "prompt-upgrade"
    , View.column
        ~style:
          (style
             [ Gap (px 7.)
             ; Padding_top (px 8.)
             ; Border_top_width 1.
             ; Border_color Theme.line
             ])
        content ))
;;

let sheet ~compact mounted =
  Option.map (Mounted.prompt_upgrade_form mounted) ~f:(fun form ->
    let info = Model.present form in
    let decision, confirm_enabled =
      match info.decision with
      | Review -> "Upgrade prompt", true
      | Moderator_consent approved -> "Upgrade prompt", approved
      | Submitting -> "Checking runtime…", false
      | Check_original -> "Check receipt", true
      | Rejected _ -> "Upgrade prompt", false
    in
    let catalog_identity = P.Id.Prompt_definition.to_string info.identity in
    let catalog =
      match info.name with
      | None -> Theme.mono ~size:12. catalog_identity
      | Some name ->
        let accessibility =
          Accessibility.create
            ~role:Group
            ~label:("Catalog definition " ^ catalog_identity)
            ()
          |> Or_error.ok_exn
        in
        View.with_accessibility
          (View.row [ text ~size:13. ~weight:620 name ])
          accessibility
        |> Or_error.ok_exn
    in
    let fields =
      [ text
          ~size:12.
          ~tone:Muted
          ("Verified catalog source · " ^ Mounted.host_name mounted)
      ; catalog
      ]
      @ Option.to_list (Option.map info.installed ~f:(revision "Current pin"))
      @ [ revision "Reviewed target" info.target ]
    in
    let confirmation =
      match info.decision with
      | Moderator_consent approved ->
        [ View.checkbox
            ~key:(key "allow-moderator-migration")
            ~style:(style (Theme.text_style ~size:13. ~weight:560 ~tone:Primary))
            ~state:(if approved then Checked else Unchecked)
            ~on_toggle:(fun () -> Mounted.consent_prompt_upgrade mounted form)
            "Approve moderator replacement"
        ; text ~size:12. ~tone:Attention "This resets the current moderator state."
        ]
      | Check_original ->
        [ text
            ~size:13.
            ~tone:Attention
            "Check the exact original request before attempting another upgrade."
        ]
      | Rejected message -> [ text ~size:13. ~tone:Attention message ]
      | Review | Submitting -> []
    in
    Confirmation_sheet.create_with_content
      ~key:(key ("prompt-upgrade-" ^ Model.id form))
      ~standard:true
      ~title:"Upgrade pinned prompt"
      ~subtitle:
        "The session stays stopped and keeps its identity, generation and history."
      ~width:510.
      ~body_max_height:(if compact then 290. else 390.)
      ~content:
        (View.column
           ~style:(style [ Gap (px 9.); Min_width (px 0.) ])
           (View.column
              ~style:
                (style
                   [ Gap (px 6.)
                   ; Padding (px 10.)
                   ; Border_width 1.
                   ; Border_color Theme.line
                   ; Radius 7.
                   ; Background (Background.solid Theme.canvas)
                   ])
              fields
            :: confirmation))
      ~cancel:(fun () -> Mounted.dismiss_prompt_upgrade mounted form)
      ~confirm_label:decision
      ~confirm:(fun () -> Mounted.confirm_prompt_upgrade mounted form)
      ~confirm_enabled
      ~destructive:false
      ~compact
      ())
;;
