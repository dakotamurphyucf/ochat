open! Core
open Gpuio
open Ochat_desktop_ui
open Style.Property
module P = Agent_protocol
module Client = Agent_client.Recovery_windows.Selected
module Citation = P.Recovery_window.Citation
module Theme = Desktop_theme

type t =
  { citation : Citation.t
  ; role : P.Recovery_history_request.role
  ; cut_revision : int64
  ; excerpt : P.Recovery_text_range.Reply.t option
  }

let changed () =
  P.Error.create
    Conflict
    ~message:"The checkpoint target is no longer available."
    ~retryable:true
    ()
;;

let read controls ~cut_revision (target : P.Recovery_context_facts.Target.t) =
  let open Result.Let_syntax in
  let window = Citation.scope target.citation in
  let%bind page = P.Page.Request.create ~limit:1 () in
  let%bind request =
    P.Recovery_history_request.create
      ~session:(P.Recovery_window.Scope.session window)
      ~window
      ~family:Canonical
      ~ordinals:(target.ordinal, target.ordinal + 1)
      ~page
      List_items
  in
  let%bind page = Client.query controls request in
  match page.rows with
  | [ row ]
    when Citation.equal row.citation target.citation
         && Int.equal row.ordinal target.ordinal ->
    let%map excerpt =
      match target.excerpt with
      | None -> Ok None
      | Some request -> Client.read_text controls request |> Result.map ~f:Option.some
    in
    { citation = target.citation; role = row.role; cut_revision; excerpt }
  | _ -> Error (changed ())
;;

let style = Style.create_exn
let px = Length.px_exn
let key = Key.of_string_exn

let render selected ~return =
  let identity, detail, contents =
    match selected with
    | None ->
      ( "stale"
      , "This historical message is no longer verified."
      , [ Theme.text
            ~size:13.
            ~tone:Secondary
            "Return to the current conversation and refresh Recovery to verify the \
             checkpoint."
        ] )
    | Some selected ->
      let role =
        match selected.role with
        | User -> "You"
        | Assistant -> "Assistant"
        | Developer | Tool_result -> "Message"
      in
      let contents =
        match selected.excerpt with
        | None ->
          [ Theme.text ~size:13. ~tone:Muted "No text is available for this message." ]
        | Some excerpt ->
          [ Theme.text ~size:14. ~tone:Primary excerpt.text ]
          @
          if Option.is_some excerpt.next_offset
          then
            [ Theme.text
                ~size:12.
                ~tone:Muted
                "The excerpt ends before the end of the message."
            ]
          else []
      in
      ( P.History.Id.to_string (Citation.occurrence selected.citation)
      , Printf.sprintf
          "Last included message · %s · archived cut r%Ld"
          role
          selected.cut_revision
      , contents )
  in
  let return =
    View.focus_scope
      ~key:(key ("checkpoint-focus-" ^ identity))
      ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:false ())
      [ Theme.button
          ~kind:Quiet
          ~label:"Return to current conversation"
          ~on_press:return
          ()
      ]
  in
  View.column
    ~key:(key "checkpoint-history-reading")
    ~style:
      (style
         [ Grow 1.
         ; Min_width (px 0.)
         ; Min_height (px 0.)
         ; Gap (px 12.)
         ; Padding_top (px 16.)
         ; Overflow_y Scroll
         ])
    [ return
    ; Theme.text ~size:17. ~weight:660 "Checkpoint in history"
    ; View.column
        ~style:
          (style
             [ Gap (px 8.)
             ; Padding_top (px 12.)
             ; Padding_bottom (px 12.)
             ; Padding_left (px 12.)
             ; Padding_right (px 12.)
             ; Background (Background.solid Theme.panel)
             ; Border_color Theme.line
             ; Border_width 1.
             ; Radius 9.
             ])
        (Theme.text ~size:12. ~tone:Muted detail :: contents)
    ]
;;
