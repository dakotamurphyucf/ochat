open! Core
module P = Agent_protocol
module H = P.Public.History
module Payload = History_entry.Payload

let add_folded buffer scalar =
  match Uucp.Case.Fold.fold scalar with
  | `Self -> Uutf.Buffer.add_utf_8 buffer scalar
  | `Uchars scalars -> List.iter scalars ~f:(Uutf.Buffer.add_utf_8 buffer)
;;

module Term = struct
  type t = String.Search_pattern.t

  type error =
    | Empty
    | Too_long
    | Invalid_text

  let create value =
    if String.length value > 256
    then Error Too_long
    else (
      let value = String.strip value in
      if String.is_empty value
      then Error Empty
      else if not (String.Utf8.is_valid value)
      then Error Invalid_text
      else (
        let buffer = Buffer.create (String.length value) in
        Uutf.String.fold_utf_8
          (fun () _ -> function
             | `Uchar scalar -> add_folded buffer scalar
             | `Malformed _ -> ())
          ()
          value;
        Ok (String.Search_pattern.create (Buffer.contents buffer))))
  ;;
end

type hit =
  { anchor : P.History.Window_request.anchor
  ; part : int
  ; start_byte : int
  ; stop_byte : int
  }

type examined =
  { hits : hit list
  ; omitted : bool
  }

type range =
  { start_byte : int
  ; stop_byte : int
  }

let match_range (pattern : Term.t) value =
  let bytes = String.length (String.Search_pattern.pattern pattern) in
  if String.for_all value ~f:(fun char -> Char.to_int char < 128)
  then
    String.Search_pattern.index pattern ~in_:(String.lowercase value)
    |> Option.map ~f:(fun start_byte -> { start_byte; stop_byte = start_byte + bytes })
  else if not (String.Utf8.is_valid value)
  then None
  else (
    let buffer = Buffer.create (String.length value) in
    let boundaries =
      Uutf.String.fold_utf_8
        (fun boundaries offset -> function
           | `Uchar scalar ->
             let at = Buffer.length buffer in
             add_folded buffer scalar;
             (at, offset) :: boundaries
           | `Malformed _ -> boundaries)
        []
        value
    in
    let text = Buffer.contents buffer in
    let boundaries =
      Array.of_list (List.rev ((String.length text, String.length value) :: boundaries))
    in
    let boundary index =
      Array.binary_search
        boundaries
        ~compare:(fun (key, _) index -> Int.compare key index)
        `First_equal_to
        index
      |> Option.map ~f:(fun at -> snd boundaries.(at))
    in
    let rec next pos =
      match String.Search_pattern.index pattern ~in_:text ~pos with
      | None -> None
      | Some start ->
        (match boundary start, boundary (start + bytes) with
         | Some start_byte, Some stop_byte -> Some { start_byte; stop_byte }
         | _ -> next (start + 1))
    in
    next 0)
;;

let parts (entry : H.t) =
  match entry.provenance, entry.body with
  | Canonical, Full payload ->
    (match Payload.Semantic.view (Payload.semantic payload) with
     | Message { role = User | Assistant; content; _ } ->
       List.map content ~f:(function
         | Text { text; _ } | Refusal text -> Some text
         | Image _ | Unknown _ -> None)
     | _ -> [])
  | Canonical, Visible (Message { role = User | Assistant; content; _ }) ->
    List.map content ~f:(function
      | Text text | Refusal text -> Some text
      | Image _ | Redacted_part _ -> None)
  | _ -> []
;;

let examine term (page : Agent_client.Session_handle.history_page) =
  let window = page.window in
  (* Every ordinary partial page is structurally incomplete on the wire.
     That alone does not imply a missing message across continued pages. *)
  let omitted =
    window.reached_start && window.reached_end && not window.structurally_complete
  in
  List.fold window.entries ~init:{ hits = []; omitted } ~f:(fun examined entry ->
    let omitted =
      match entry.H.body, entry.provenance with
      | Oversized _, Canonical -> true
      | _ -> examined.omitted
    in
    let hit =
      List.find_mapi (parts entry) ~f:(fun part text ->
        Option.bind text ~f:(fun text ->
          Option.map (match_range term text) ~f:(fun range ->
            let anchor =
              { P.History.Window_request.id = entry.id
              ; content_revision = entry.content_revision
              ; generation = page.generation
              }
            in
            { anchor; part; start_byte = range.start_byte; stop_byte = range.stop_byte })))
    in
    { hits =
        (match hit with
         | None -> examined.hits
         | Some hit -> hit :: examined.hits)
    ; omitted
    })
;;

type fragment =
  { before : string
  ; matched : string
  ; after : string
  ; clipped_before : bool
  ; clipped_after : bool
  }

let fragment value ~start_byte ~stop_byte =
  let length = String.length value in
  let is_boundary offset =
    Int.equal offset length || Char.to_int value.[offset] land 0xc0 <> 0x80
  in
  let rec left offset = if is_boundary offset then offset else left (offset - 1) in
  let rec right offset = if is_boundary offset then offset else right (offset + 1) in
  let first = left (Int.max 0 (start_byte - 384)) in
  let last = right (Int.min length (stop_byte + 384)) in
  { before = String.sub value ~pos:first ~len:(start_byte - first)
  ; matched = String.sub value ~pos:start_byte ~len:(stop_byte - start_byte)
  ; after = String.sub value ~pos:stop_byte ~len:(last - stop_byte)
  ; clipped_before = first > 0
  ; clipped_after = last < length
  }
;;

let resolve term (hit : hit) (page : Agent_client.Session_handle.history_page) =
  let open Option.Let_syntax in
  let anchor = hit.anchor in
  if not (Int.equal page.generation anchor.generation)
  then None
  else (
    let%bind row =
      List.find page.window.entries ~f:(fun row ->
        P.History.Id.equal row.id anchor.id
        && P.History.Content_revision.equal row.content_revision anchor.content_revision)
    in
    let%bind text = List.nth (parts row) hit.part |> Option.join in
    let%bind range = match_range term text in
    if
      Int.equal range.start_byte hit.start_byte && Int.equal range.stop_byte hit.stop_byte
    then Some (fragment text ~start_byte:range.start_byte ~stop_byte:range.stop_byte)
    else None)
;;
