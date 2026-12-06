open! Core
module A = Agent_protocol.Authoring
module Bytes = Chatml_source
module Position = Chatml_editor_position
module Range = A.Analysis.Byte_range

type index =
  { metadata : A.Source.t
  ; source : Bytes.t
  ; positions : Position.t
  }

let create metadata ~contents =
  let checkpoint = Eio.Fiber.check in
  let open Option.Let_syntax in
  let%bind () =
    Option.some_if (Int.equal (String.length contents) (A.Source.byte_length metadata)) ()
  in
  let%bind source =
    Bytes.create
      (A.Source.id metadata)
      ~contents
      ~expected_digest:(Some (A.Source.digest metadata))
      ~max_bytes:(Some (A.Source.byte_length metadata))
      ~checkpoint
    |> Result.ok
  in
  let%map positions =
    Position.create source ~max_index_entries:131_072 ~checkpoint |> Result.ok
  in
  { metadata; source; positions }
;;

type exact =
  { source : A.Source.t
  ; bytes : Bytes.Location.t
  ; utf16 : Position.Range.t
  ; grapheme_column : int
  }

type attribution =
  | Exact of exact
  | Exact_unavailable of Range.t
  | Approximate of Range.t
  | External of
      { member : string
      ; digest : Bytes.Digest.t
      ; start_byte : int
      ; end_byte : int
      ; admitted : exact option
      }

type site =
  { native : Range.t
  ; attribution : attribution
  }

let exact (index : index) ~start_byte ~end_byte =
  let open Option.Let_syntax in
  let checkpoint = Eio.Fiber.check in
  let%bind bytes =
    Bytes.locate index.source ~start_byte ~end_byte ~checkpoint |> Result.ok
  in
  let%bind utf16 =
    Position.range_of_location index.positions ~encoding:Utf16_units bytes ~checkpoint
    |> Result.ok
  in
  let line = Position.Range.start utf16 |> Position.Position.line in
  let%bind beginning = Position.Position.create ~line ~column:0 |> Result.ok in
  let%map line_byte =
    Position.byte_offset_of_position
      index.positions
      ~encoding:Utf8_bytes
      beginning
      ~checkpoint
    |> Result.ok
  in
  let prefix =
    String.sub (Bytes.contents index.source) ~pos:line_byte ~len:(start_byte - line_byte)
  in
  let grapheme_column =
    Uuseg_string.fold_utf_8
      `Grapheme_cluster
      (fun count _ ->
         if count land 255 = 0 then checkpoint ();
         count + 1)
      0
      prefix
  in
  { source = index.metadata; bytes; utf16; grapheme_column }
;;

let exact_range range ~authored =
  let open Option.Let_syntax in
  let source = Range.source range in
  let%bind index = authored source in
  let%bind () = Option.some_if (A.Source.equal source index.metadata) () in
  exact index ~start_byte:(Range.start_byte range) ~end_byte:(Range.end_byte range)
;;

let project site ~authored ~external_read =
  let native = A.Analysis.Site.native site in
  let authored_range range =
    match exact_range range ~authored with
    | Some range -> Exact range
    | None -> Exact_unavailable range
  in
  let attribution =
    match A.Analysis.Site.projection site with
    | None -> authored_range native
    | Some (Authored_exact range) -> authored_range range
    | Some (Approximate_declaration range) -> Approximate range
    | Some (External_origin { member; body_digest = digest; start_byte; end_byte }) ->
      let admitted =
        let open Option.Let_syntax in
        let%bind index = external_read ~member ~digest in
        let%bind () =
          Option.some_if
            (String.equal member (Bytes.Id.relative_path (A.Source.id index.metadata))
             && Bytes.Digest.equal digest (A.Source.digest index.metadata))
            ()
        in
        exact index ~start_byte ~end_byte
      in
      External { member; digest; start_byte; end_byte; admitted }
  in
  { native; attribution }
;;
