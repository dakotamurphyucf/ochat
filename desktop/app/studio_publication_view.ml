open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module UI = Ochat_desktop_ui
module Studio = Desktop_studio
module Review = Studio.Publication_review
module Stage = Studio_publication_owner.View
module Theme = Desktop_theme
module Cont = Bonsai.Cont
module Var = Cont.Expert.Var
module Effect = Bonsai.Effect

type t =
  { publish : unit -> Workbench.action
  ; sheet :
      resources:Resources.registered -> compact:bool -> Workbench.action View.t option
  ; banner : compact:bool -> Workbench.action View.t option
  }

let px = Length.px_exn
let pc = Length.percent_exn
let css = Style.create_exn
let revision digest = Chatml_source.Digest.to_hex digest |> Fn.flip String.prefix 12

let copy ?(weight = 500) ~tone message =
  View.text
    ~style:
      (css
         (Theme.text_style ~size:12. ~weight ~tone
          @ [ Min_width (px 0.); Max_width (pc 100.); White_space Normal ]))
    message
;;

let review_card review =
  View.row
    ~style:
      (css
         [ Width (pc 100.)
         ; Padding (px 9.)
         ; Gap (px 7.)
         ; Wrap Wrap
         ; Justify_content Space_between
         ; Background (Background.solid Theme.raised)
         ; Radius 5.
         ; Border_width 1.
         ; Border_color Theme.line
         ])
    [ Theme.text ~weight:600 ~size:12. ("Saved " ^ revision (Review.revision review))
    ; copy ~tone:Muted (Review.destination review)
    ]
;;

let render_review studio form review ~resources ~compact =
  let cancel () = Effect.of_thunk (fun () -> Var.set form None) in
  let confirm () =
    let open Effect.Let_syntax in
    let%bind () = cancel () in
    Studio.publish_review studio review
  in
  let operation, original, confirm_label =
    match Review.original_key review with
    | None ->
      ( "Publish this complete saved Project as an immutable bundle on the verified \
         runtime."
      , []
      , "Publish revision" )
    | Some key ->
      ( "Publish a new standalone revision without the original session context."
      , [ copy
            ~tone:Muted
            ("The earlier request stays available for status checks. "
             ^ Agent_protocol.Idempotency_key.to_string key)
        ]
      , "Publish standalone revision" )
  in
  let contents =
    View.column
      ~style:(css [ Gap (px 9.); Width (pc 100.) ])
      ([ copy ~tone:Muted operation
       ; review_card review
       ; copy
           ~tone:Muted
           (sprintf "Includes all %d saved Project members." (Review.member_count review))
       ; copy ~tone:Attention "Unsaved edits stay in the editor."
       ]
       @ original)
  in
  Confirmation_sheet.create_with_content
    ~key:(Key.of_string_exn "studio-publish-revision")
    ~title:"Publish revision"
    ~focus_cancel:true
    ~width:416.
    ~body_max_height:(if compact then 260. else 340.)
    ~close:(resources, "Close Publish revision")
    ~leading:(Studio_widgets.sheet_glyph ~form:true resources Cloud_upload)
    ~content:contents
    ~cancel
    ~confirm_label
    ~confirm
    ~confirm_enabled:(Studio.publication_review_current studio review)
    ~destructive:false
    ~compact
    ()
;;

let state_banner
      studio
      observed
      ~destination
      (view : Stage.t)
      ~review_independent
      ~compact
  =
  let open Stage in
  let buttons =
    List.map ~f:(fun (label, action) ->
      Studio_widgets.button
        ~compact
        ~kind:Theme.Default
        ~enabled:(not view.busy)
        label
        (fun () -> Studio.act studio observed action))
  in
  let check = "Check status", fun () -> Studio.check_publication studio in
  let dismiss = "Dismiss", fun () -> Studio.dismiss_publication studio in
  let label, description, tone, actions, show_key =
    match view.stage with
    | Dispatching ->
      ( "Publishing saved revision"
      , "Waiting for the runtime's receipt."
      , Theme.Muted
      , []
      , false )
    | Outcome_unknown ->
      ( "Publish outcome unknown"
      , (if view.can_review_independent
         then "Studio sent no Commit. The original remains available for status checks."
         else "Check the original request before publishing again.")
      , Attention
      , (if view.can_review_independent
         then [ check; "Review new publication…", review_independent ]
         else [ check ])
      , true )
    | Staging ->
      ( "Upload staged"
      , "The runtime has the original upload."
      , Attention
      , ([ check ]
         @
         if view.can_review_independent
         then [ "Review new publication…", review_independent ]
         else [ ("Resume publication", fun () -> Studio.resume_publication studio) ])
      , true )
    | Validating ->
      ( "Validating saved revision"
      , "The runtime has sealed the upload for validation."
      , Muted
      , [ check ]
      , true )
    | Published id ->
      ( "Publication verified"
      , Agent_protocol.Id.Authoring_bundle.to_string id
      , Muted
      , [ ("Open published bundle", fun () -> Studio.open_published studio) ]
      , false )
    | Ready id ->
      ( "Bundle ready on " ^ destination
      , Agent_protocol.Id.Authoring_bundle.to_string id
      , Muted
      , [ dismiss ]
      , false )
    | Rejected ->
      ( "Publication refused"
      , "The saved working copy is available locally."
      , Attention
      , [ dismiss ]
      , false )
    | Expired ->
      ( "Publication expired"
      , "The host no longer retains this upload."
      , Attention
      , (if view.can_review_independent
         then [ "Review new publication…", review_independent ]
         else [ dismiss ])
      , false )
  in
  let detail =
    (match view.message with
     | Some message when view.can_review_independent -> message ^ " " ^ description
     | message -> Option.value message ~default:description)
    ^
    if
      view.has_ready
      && not
           (match view.stage with
            | Ready _ -> true
            | _ -> false)
    then " The previously opened bundle is still selected."
    else ""
  in
  let key =
    Option.filter view.original_key ~f:(fun _ -> show_key)
    |> Option.to_list
    |> List.map ~f:(fun token ->
      View.text
        ~style:
          (css
             (Theme.mono_style ~size:11. ~weight:450 ~tone:Muted
              @ [ Min_width (px 0.); White_space Normal ]))
        (Agent_protocol.Idempotency_key.to_string token))
  in
  let description =
    copy ~tone:Muted ("Saved " ^ revision view.revision ^ " · " ^ detail)
  in
  let evidence =
    if compact
    then description :: key
    else
      [ View.row
          ~style:(css [ Min_width (px 0.); Column_gap (px 9.); Align_items Center ])
          (description :: key)
      ]
  in
  let stacked = compact && List.length actions > 1 in
  let controls =
    match buttons actions with
    | [] -> []
    | buttons ->
      [ View.row ~style:(css [ Shrink 0.; Gap (px 7.); Align_items Center ]) buttons ]
  in
  View.row
    ~key:(Key.of_string_exn "studio-publication-status")
    ~style:
      (css
         [ Width (pc 100.)
         ; Shrink 0.
         ; Min_height (px 43.)
         ; Padding_top (px 7.)
         ; Padding_bottom (px 7.)
         ; Padding_left (px 15.)
         ; Padding_right (px 15.)
         ; Gap (px 12.)
         ; Direction (if stacked then Column else Row)
         ; Align_items (if stacked then Start else Center)
         ; Border_bottom_width 1.
         ; Border_color Theme.line
         ; Background
             (Background.solid
                (match tone with
                 | Attention -> Color.rgb_exn 0x2d2931
                 | _ -> Theme.panel))
         ])
    (View.column
       ~style:(css [ Grow 1.; Min_width (px 0.); Gap (px 4.) ])
       (copy ~weight:600 ~tone label :: evidence)
     :: controls)
;;

let retained_banner studio observed (original : Stage.retained) ~compact =
  let detail =
    match original.stage with
    | Dispatching | Outcome_unknown -> "Outcome unknown"
    | Staging -> "Upload staged"
    | Validating -> "Validating"
    | Published id | Ready id ->
      "Published · " ^ Agent_protocol.Id.Authoring_bundle.to_string id
    | Rejected -> "Publication refused"
    | Expired -> "Publication expired"
  in
  let key = Agent_protocol.Idempotency_key.to_string original.key in
  View.row
    ~key:(Key.of_string_exn "studio-earlier-publication")
    ~style:
      (css
         [ Width (pc 100.)
         ; Shrink 0.
         ; Padding_top (px 7.)
         ; Padding_bottom (px 7.)
         ; Padding_left (px 15.)
         ; Padding_right (px 15.)
         ; Gap (px 7.)
         ; Align_items Center
         ; Border_bottom_width 1.
         ; Border_color Theme.line
         ; Background (Background.solid Theme.panel)
         ])
    [ View.column
        ~style:(css [ Grow 1.; Min_width (px 0.); Gap (px 4.) ])
        ([ copy ~weight:600 ~tone:Muted ("Earlier publication · " ^ detail)
         ; View.text
             ~style:
               (css
                  (Theme.mono_style ~size:11. ~weight:450 ~tone:Muted
                   @ [ Min_width (px 0.); White_space Normal ]))
             ("Saved " ^ revision original.revision ^ " · " ^ key)
         ]
         @ List.map (Option.to_list original.message) ~f:(copy ~tone:Muted))
    ; Studio_widgets.button
        ~compact
        ~kind:Theme.Default
        ~enabled:(not original.busy)
        "Check original status"
        (fun () ->
           Studio.act studio observed (fun () ->
             Studio.check_retained_publication studio original.key))
    ]
;;

let component studio graph =
  let open Cont.Let_syntax in
  let form = Var.create None in
  let open_review ~independent () =
    Effect.of_thunk (fun () ->
      Option.iter (Studio.review_publication studio ~independent) ~f:(fun review ->
        Var.set form (Some review)))
  in
  let%arr form_value = Var.value form
  and _current = Studio.changes studio in
  let observed = Studio.view studio in
  { publish = (fun () -> Studio.act studio observed (open_review ~independent:false))
  ; sheet =
      (fun ~resources ~compact ->
        Option.map
          (Option.filter form_value ~f:(Studio.publication_review_current studio))
          ~f:(fun review -> render_review studio form review ~resources ~compact))
  ; banner =
      (fun ~compact ->
        let active =
          Option.map (Studio.publication_view studio) ~f:(fun (destination, view) ->
            state_banner
              studio
              observed
              ~destination
              view
              ~review_independent:(open_review ~independent:true)
              ~compact)
        in
        let original =
          Option.map (Studio.retained_publication_view studio) ~f:(fun original ->
            retained_banner studio observed original ~compact)
        in
        match active, original with
        | None, other | other, None -> other
        | Some active, Some original ->
          Some
            (View.column ~style:(css [ Width (pc 100.); Shrink 0. ]) [ active; original ]))
  }
;;
