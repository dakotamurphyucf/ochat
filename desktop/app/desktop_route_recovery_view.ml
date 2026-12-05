open! Core
open Ochat_desktop_ui
module View = Gpuio.View
module Conversation = Ochat_desktop_conversation.Conversation_view

let px = Gpuio.Length.px_exn
let style = Gpuio.Style.create_exn

let saved (view : Desktop_route_recovery.saved_view) ~layout ~resources ~overview ~connect
  =
  let composer =
    { Conversation.editor = (fun ~style:_ -> View.column [])
    ; has_text = false
    ; draft_restored = false
    ; command_line = false
    ; command_button = None
    ; command_menu = None
    ; submitting = false
    ; cancelling = false
    }
  in
  let actions =
    { Conversation.overview
    ; submit = None
    ; cancel = None
    ; start = None
    ; reconnect = None
    ; manage_connection = None
    ; reconcile = None
    ; load_older = None
    ; jump_to_latest = None
    }
  in
  let notice =
    { Conversation.title = "Saved history"
    ; detail = "Connect This Mac to return to the live conversation."
    ; tone = Muted
    }
  in
  Conversation.render
    ~layout
    ~resources
    ~identity:
      { agent = "Pinned agent definition"
      ; workspace = "Saved workspace"
      ; host = "This Mac"
      }
    ~state:None
    ~composer
    ~actions
    ~reading:(Conversation.Reading.current view.reading)
    ~notice:(Some notice)
    ~saved_projection:view.projection
    ~delivery_actions:[ "Connect This Mac", connect ]
    ()
;;

let banner (content : Workbench.content) ~layout ~detail ~primary ~dismiss =
  let action (label, on_press) =
    Desktop_theme.button
      ~kind:Quiet
      ~compact:(Workbench.Layout.compact layout)
      ~label
      ~on_press
      ()
  in
  let banner =
    View.column
      ~key:(Gpuio.Key.of_string_exn "previous-conversation-recovery")
      ~style:(style [ Shrink 0.; Padding (px 12.); Gap (px 6.) ])
      [ Desktop_theme.text ~weight:650 "Previous conversation"
      ; Desktop_theme.text ~tone:Secondary detail
      ; View.row
          ~style:(style [ Wrap Wrap; Gap (px 8.) ])
          (List.map (Option.to_list primary @ [ "Dismiss", dismiss ]) ~f:action)
      ]
  in
  { content with
    body =
      View.column
        ~style:(style [ Grow 1.; Min_height (px 0.); Min_width (px 0.) ])
        [ banner; content.body ]
  }
;;
