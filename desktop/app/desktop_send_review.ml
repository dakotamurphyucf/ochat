open! Core
open Ochat_desktop_ui
module Effect = Bonsai.Effect

type decision =
  | Aside
  | Separate

type offer =
  { decision : decision
  ; current : unit -> bool
  ; confirm : unit -> Workbench.action
  }

type t = { mutable offer : offer option }

let create () = { offer = None }
let dismiss t = t.offer <- None

let open_ t decision ~current ~confirm ~changed =
  if current ()
  then (
    t.offer <- Some { decision; current; confirm };
    changed ())
;;

let set_aside t = open_ t Aside
let separate t = open_ t Separate

let sheet t ~changed ~compact =
  Option.bind t.offer ~f:(fun offer ->
    if not (offer.current ())
    then (
      dismiss t;
      None)
    else (
      let title, detail, label =
        match offer.decision with
        | Aside ->
          ( "Set the original message aside?"
          , "The host may already have processed the original. Its outcome stays unknown \
             and you can still check its receipt. Your draft stays here if you choose to \
             send a new message."
          , "Set original aside" )
        | Separate ->
          ( "Send a separate message?"
          , "This draft matches the earlier message. The host may already have processed \
             that request. Sending now starts independent work with this same text."
          , "Send new message" )
      in
      let finish accept () =
        Effect.bind
          (Effect.of_thunk (fun () ->
             if not (Option.exists t.offer ~f:(phys_equal offer))
             then Effect.Ignore
             else (
               dismiss t;
               changed ();
               if accept && offer.current () then offer.confirm () else Effect.Ignore)))
          ~f:Fn.id
      in
      Some
        (Confirmation_sheet.create_with_content
           ~key:(Gpuio.Key.of_string_exn "review-original-send")
           ~title
           ~appearance:Compact_decision
           ~width:510.
           ~content:
             (Gpuio.View.text
                ~style:
                  (Gpuio.Style.create_exn
                     (Desktop_theme.text_style ~size:13. ~weight:500 ~tone:Secondary
                      @ [ Min_width (Gpuio.Length.px_exn 0.); White_space Normal ]))
                detail)
           ~cancel:(finish false)
           ~confirm_label:label
           ~confirm:(finish true)
           ~confirm_enabled:true
           ~destructive:false
           ~compact
           ())))
;;
