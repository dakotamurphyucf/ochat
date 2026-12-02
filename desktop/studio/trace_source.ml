open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_trace_wire
module Capture = Studio_testing.Run_capture

type t =
  { location : Wire.Location.t
  ; excerpt : string
  ; start_in_excerpt : int
  ; end_in_excerpt : int
  }

let location t = t.location
let excerpt t = t.excerpt
let start_in_excerpt t = t.start_in_excerpt
let end_in_excerpt t = t.end_in_excerpt
let error code message = Protocol.Error.create code ~message ~retryable:false ()

let boundary contents offset =
  Int.equal offset (String.length contents)
  || Char.to_int contents.[offset] land 0xc0 <> 0x80
;;

let editor_boundary contents offset =
  boundary contents offset
  && not
       (offset > 0
        && offset < String.length contents
        && Char.equal contents.[offset - 1] '\r'
        && Char.equal contents.[offset] '\n')
;;

let newline_at contents offset =
  Char.equal contents.[offset] '\n'
  || (Char.equal contents.[offset] '\r'
      && (offset + 1 = String.length contents
          || not (Char.equal contents.[offset + 1] '\n')))
;;

let project_excerpt contents location =
  let start_byte = Wire.Location.start_byte location in
  let end_byte = Wire.Location.end_byte location in
  if end_byte - start_byte > 4096
  then Error (error Resource_limit "Captured source range exceeds the excerpt limit")
  else if
    not
      (String.Utf8.is_valid contents
       && editor_boundary contents start_byte
       && editor_boundary contents end_byte
       && not (String.contains contents '\000'))
  then Error (error Invalid_state "Captured source has no exact UTF-8 display range")
  else (
    let left_limit = Int.max 0 (start_byte - 192) in
    let right_limit = Int.min (String.length contents) (end_byte + 192) in
    let rec left offset lines =
      if offset <= left_limit
      then offset
      else if newline_at contents (offset - 1)
      then if lines = 2 then offset else left (offset - 1) (lines + 1)
      else left (offset - 1) lines
    in
    let rec right offset lines =
      if offset >= right_limit
      then offset
      else if newline_at contents offset
      then if lines = 2 then offset else right (offset + 1) (lines + 1)
      else right (offset + 1) lines
    in
    let rec advance offset =
      if editor_boundary contents offset then offset else advance (offset + 1)
    in
    let rec retreat offset =
      if editor_boundary contents offset then offset else retreat (offset - 1)
    in
    let first = advance (left start_byte 0) in
    let last = retreat (right end_byte 0) in
    Ok
      { location
      ; excerpt = String.sub contents ~pos:first ~len:(last - first)
      ; start_in_excerpt = start_byte - first
      ; end_in_excerpt = end_byte - first
      })
;;

let read capture ~connection location =
  let open Result.Let_syntax in
  let module Read = Protocol.Authoring.Source_read.Read_result in
  let source_id = Wire.Location.source location in
  let digest = Wire.Location.digest location in
  let%bind read = Capture.read_source capture ~connection source_id in
  let metadata = Read.source read in
  if
    not
      (Chatml_source.Id.equal source_id (Protocol.Authoring.Source.id metadata)
       && Chatml_source.Digest.equal digest (Protocol.Authoring.Source.digest metadata))
  then Error (error Operation_not_found "The captured source revision is unavailable")
  else (
    let contents = Read.contents read in
    let%bind () =
      if String.length contents <= 1024 * 1024
      then Ok ()
      else Error (error Resource_limit "Captured source exceeds the local read limit")
    in
    let%bind source =
      Chatml_source.create
        source_id
        ~contents
        ~expected_digest:(Some digest)
        ~max_bytes:None
        ~checkpoint:Eio.Fiber.check
      |> Result.map_error ~f:(fun _ ->
        error Conflict "Captured source bytes differ from the selected digest")
    in
    let%bind mapped =
      Chatml_source.locate
        source
        ~start_byte:(Wire.Location.start_byte location)
        ~end_byte:(Wire.Location.end_byte location)
        ~checkpoint:Eio.Fiber.check
      |> Result.map_error ~f:(fun _ ->
        error Conflict "The trace range is outside the captured source")
    in
    let span = Chatml_source.Location.span mapped in
    if
      Int.equal span.left.line (Wire.Location.start_line location)
      && Int.equal span.left.column (Wire.Location.start_column location)
      && Int.equal span.right.line (Wire.Location.end_line location)
      && Int.equal span.right.column (Wire.Location.end_column location)
    then project_excerpt contents location
    else Error (error Conflict "The trace coordinates differ from the captured source"))
;;
