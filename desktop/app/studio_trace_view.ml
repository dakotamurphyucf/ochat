open! Core
module Studio = Desktop_studio
module Panel = Studio_trace_native.Trace_panel
module Service = Studio_trace.Trace_service
module Receipt = Studio_trace.Trace_receipt
module Testing = Studio_testing.Testing_service
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

type action = unit Effect.t

type t =
  { studio : Studio.t
  ; panel : Panel.t
  ; observed : Receipt.t list ref
  }

let ordered_receipts t ?prioritize available =
  (* Each producer orders its own receipts. Keep their relative arrival order
     in this window without deriving time from an opaque receipt identifier. *)
  let retained = Ref.get t.observed in
  let new_receipts =
    List.filter available ~f:(fun receipt ->
      not (List.exists retained ~f:(Receipt.equal receipt)))
  in
  let seen =
    List.filter_map retained ~f:(fun receipt ->
      List.find available ~f:(Receipt.equal receipt))
  in
  let known = new_receipts @ seen in
  let result =
    match
      Option.bind prioritize ~f:(fun receipt ->
        List.find known ~f:(Receipt.equal receipt))
    with
    | None -> known
    | Some first ->
      first :: List.filter known ~f:(fun receipt -> not (Receipt.equal first receipt))
  in
  t.observed := result;
  List.take result 24
;;

let show t receipt =
  Effect.bind
    (Effect.of_thunk (fun () ->
       ordered_receipts t ~prioritize:receipt (Studio.trace_receipts t.studio)))
    ~f:(Panel.set_receipts t.panel ~select:receipt)
;;

let show_testing t link =
  let find () =
    Studio.trace_receipts t.studio
    |> List.find ~f:(fun receipt -> Receipt.matches_testing_link receipt link)
  in
  Effect.bind (Effect.of_thunk find) ~f:(function
    | Some receipt -> show t receipt
    | None -> Effect.Ignore)
;;

let activate t =
  Effect.bind
    (Effect.of_thunk (fun () -> ordered_receipts t (Studio.trace_receipts t.studio)))
    ~f:(Panel.activate t.panel)
;;

let deactivate t = Panel.deactivate t.panel

let component studio ~window ~clock graph =
  let service = Service.create_routed ~route:(Studio.trace_route studio) in
  let reveal =
    Studio_editor_navigation.reveal_trace studio ~window ~pause:(fun () ->
      Eio.Time.Mono.sleep clock 0.015)
  in
  let panel = Panel.create window ~service ~reveal graph in
  let observed = ref [] in
  let open Cont.Let_syntax in
  let t =
    let%arr panel = panel in
    { studio; panel; observed }
  in
  let receipts =
    let%arr _revision = Studio.changes studio in
    Studio.trace_receipts studio
  in
  let same_receipts =
    List.equal (fun a b ->
      Receipt.equal a b && Receipt.equal_outcome (Receipt.outcome a) (Receipt.outcome b))
  in
  let on_change =
    let%arr t = t in
    fun receipts ->
      Effect.bind
        (Effect.of_thunk (fun () -> ordered_receipts t receipts))
        ~f:(fun receipts -> Panel.set_receipts t.panel receipts)
  in
  Cont.Edge.on_change receipts ~equal:same_receipts ~callback:on_change graph;
  t
;;

let render t = Panel.render t.panel
let overlay t = Panel.overlay t.panel
