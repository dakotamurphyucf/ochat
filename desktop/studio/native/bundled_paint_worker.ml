open! Core
module Syntax = Bundled_textmate

type request =
  { kind : Syntax.Kind.t
  ; contents : string
  ; cancelled : bool Atomic.t
  ; reply : Syntax.outcome Eio.Promise.u
  }

type lane =
  { requests : request Eio.Stream.t
  ; stopped : unit Eio.Promise.t
  }

type t = lane option Lazy.t

let create scope ~domain_mgr =
  lazy
    (let requests = Eio.Stream.create 0 in
     let stopped, stop = Eio.Promise.create () in
     let serve () =
       let cache = Syntax.Cache.create () in
       while true do
         let request = Eio.Stream.take requests in
         let should_stop () =
           Eio.Fiber.check ();
           Atomic.get request.cancelled
         in
         let result =
           Syntax.highlight cache request.kind ~contents:request.contents ~should_stop
         in
         Eio.Promise.resolve request.reply result
       done
     in
     let f () =
       Exn.protect
         ~f:(fun () -> Eio.Domain_manager.run domain_mgr serve)
         ~finally:(fun () -> Eio.Promise.resolve stop ())
     in
     Gpuio_eio.Scope.start scope ~f ~on_result:(fun _ -> Bonsai.Effect.Ignore)
     |> Result.ok
     |> Option.map ~f:(fun _ -> { requests; stopped }))
;;

let highlight t kind ~contents =
  match Lazy.force t with
  | None -> Syntax.Unavailable
  | Some { requests; stopped } ->
    let result, reply = Eio.Promise.create () in
    let cancelled = Atomic.make false in
    Exn.protect
      ~f:(fun () ->
        Eio.Fiber.first
          (fun () ->
             Eio.Stream.add requests { kind; contents; cancelled; reply };
             Eio.Promise.await result)
          (fun () ->
             Eio.Promise.await stopped;
             Syntax.Unavailable))
      ~finally:(fun () -> Atomic.set cancelled true)
;;

let native_spans spans =
  let module Native = Gpuio.Editor_document.Highlight in
  let convert (span : Syntax.Span.t) =
    let open Result.Let_syntax in
    let%bind foreground = Gpuio.Color_value.Rgba.of_hex (Syntax.Ink.hex span.ink) in
    Native.Span.create ~byte_start:span.byte_start ~byte_end:span.byte_end ~foreground
  in
  List.map spans ~f:convert
  |> Or_error.combine_errors
  |> Result.bind ~f:Native.Spans.create
  |> Result.ok
;;
