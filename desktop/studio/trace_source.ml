open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_trace_wire
module Capture = Studio_testing.Run_capture

module Line_endings = struct
  type t =
    | No_breaks
    | Lf
    | Cr_lf
    | Cr
    | Mixed
  [@@deriving equal]

  let of_contents contents =
    let length = String.length contents in
    let add current seen =
      if equal current No_breaks || equal current seen then seen else Mixed
    in
    let rec scan current index =
      if index >= length || equal current Mixed
      then current
      else (
        match contents.[index] with
        | '\r' when index + 1 < length && Char.equal contents.[index + 1] '\n' ->
          scan (add current Cr_lf) (index + 2)
        | '\r' -> scan (add current Cr) (index + 1)
        | '\n' -> scan (add current Lf) (index + 1)
        | _ -> scan current (index + 1))
    in
    scan No_breaks 0
  ;;
end

type t =
  { location : Wire.Location.t
  ; excerpt : string
  ; start_in_excerpt : int
  ; end_in_excerpt : int
  ; line_endings : Line_endings.t
  }

let location t = t.location
let excerpt t = t.excerpt
let start_in_excerpt t = t.start_in_excerpt
let end_in_excerpt t = t.end_in_excerpt
let line_endings t = t.line_endings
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

let is_newline = function
  | '\n' | '\r' -> true
  | _ -> false
;;

let matches_coordinates location mapped =
  let span = Chatml_source.Location.span mapped in
  Int.equal span.left.line (Wire.Location.start_line location)
  && Int.equal span.left.column (Wire.Location.start_column location)
  && Int.equal span.right.line (Wire.Location.end_line location)
  && Int.equal span.right.column (Wire.Location.end_column location)
;;

let working_location source location ~destination =
  let open Option.Let_syntax in
  let%bind () =
    Option.some_if
      (Chatml_source.Id.equal (Chatml_source.id source) (Wire.Location.source location)
       && Chatml_source.Digest.equal
            (Chatml_source.digest source)
            (Wire.Location.digest location))
      ()
  in
  let start_byte = Wire.Location.start_byte location in
  let end_byte = Wire.Location.end_byte location in
  let%bind mapped =
    Chatml_source.locate
      (Chatml_source.reidentify source ~id:destination)
      ~start_byte
      ~end_byte
      ~checkpoint:Eio.Fiber.check
    |> Result.ok
  in
  let contents = Chatml_source.contents source in
  Option.some_if
    (matches_coordinates location mapped
     && editor_boundary contents start_byte
     && editor_boundary contents end_byte)
    mapped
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
    let rec left offset =
      if offset <= left_limit || is_newline contents.[offset - 1]
      then offset
      else left (offset - 1)
    in
    let rec right offset =
      if offset >= right_limit || is_newline contents.[offset]
      then offset
      else right (offset + 1)
    in
    let rec advance offset =
      if editor_boundary contents offset then offset else advance (offset + 1)
    in
    let rec retreat offset =
      if editor_boundary contents offset then offset else retreat (offset - 1)
    in
    let first = advance (left start_byte) in
    let last = retreat (right end_byte) in
    Ok
      { location
      ; excerpt = String.sub contents ~pos:first ~len:(last - first)
      ; start_in_excerpt = start_byte - first
      ; end_in_excerpt = end_byte - first
      ; line_endings = Line_endings.of_contents contents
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
    if matches_coordinates location mapped
    then project_excerpt contents location
    else Error (error Conflict "The trace coordinates differ from the captured source"))
;;
