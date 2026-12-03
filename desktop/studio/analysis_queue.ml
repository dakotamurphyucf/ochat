open! Core

type 'input observation =
  { input : 'input
  ; deadline : Mtime.t
  }

type 'input t =
  { clock : Eio.Time.Mono.ty Eio.Time.Mono.t
  ; mutable latest : 'input observation option
  ; mutable pending : 'input observation option
  ; mutable in_flight : int
  ; changed : Eio.Condition.t
  }

let create ~clock =
  { clock :> Eio.Time.Mono.ty Eio.Time.Mono.t
  ; latest = None
  ; pending = None
  ; in_flight = 0
  ; changed = Eio.Condition.create ()
  }
;;

let debounce = Mtime.Span.of_uint64_ns 180_000_000L

let offer t input ~equal =
  let equivalent observation input = equal observation.input input in
  if
    not
      (match t.latest, input with
       | None, None -> true
       | Some observation, Some input -> equivalent observation input
       | _ -> false)
  then (
    let observation =
      Option.map input ~f:(fun input ->
        let now = Eio.Time.Mono.now t.clock in
        let deadline = Option.value (Mtime.add_span now debounce) ~default:now in
        { input; deadline })
    in
    t.latest <- observation;
    t.pending <- observation;
    Eio.Condition.broadcast t.changed)
;;

let run t ~sw ~perform ~deliver =
  let admit observation =
    t.pending <- None;
    t.in_flight <- t.in_flight + 1;
    let current () = Option.exists t.latest ~f:(phys_equal observation) in
    Eio.Fiber.fork ~sw (fun () ->
      Exn.protect
        ~finally:(fun () ->
          t.in_flight <- t.in_flight - 1;
          Eio.Condition.broadcast t.changed)
        ~f:(fun () ->
          if current ()
          then (
            let result = perform observation.input ~current in
            if current () then deliver observation.input result)))
  in
  while true do
    match t.pending with
    | Some observation when t.in_flight < 2 ->
      if Mtime.compare (Eio.Time.Mono.now t.clock) observation.deadline >= 0
      then admit observation
      else
        Eio.Fiber.first
          (fun () -> Eio.Condition.await_no_mutex t.changed)
          (fun () -> Eio.Time.Mono.sleep_until t.clock observation.deadline)
    | _ -> Eio.Condition.await_no_mutex t.changed
  done
;;
