open! Core
module P = Agent_protocol
module J = P.Json_codec
module Document = Document_schema.Document
module Selection = Gpuio.Text_input.Selection
module Checkpoint = Desktop_draft_checkpoint
module Entry = Desktop_drafts.Entry

let invalid () = P.Error.invalid_request "Invalid private Conversation draft."

module Bookmark = struct
  type t = Entry.bookmark

  let create ?trailing (anchor : P.History.Window_request.anchor) ~offset =
    Option.some_if
      (anchor.generation >= 0
       && Float.is_finite offset
       && Float.(offset >= 0. && offset <= 1_000_000.)
       && Option.for_all trailing ~f:(fun (last : P.History.Window_request.anchor) ->
         Int.equal last.generation anchor.generation
         && not (P.History.Id.equal last.id anchor.id)))
      { Entry.anchor; offset; trailing }
  ;;

  let anchor (t : t) = t.anchor
  let offset (t : t) = t.offset

  let occurrence (anchor : P.History.Window_request.anchor) =
    [ "id", P.History.Id.to_json anchor.id
    ; "revision", P.History.Content_revision.to_json anchor.content_revision
    ]
  ;;

  let to_json (t : t) =
    `Object
      (occurrence t.anchor
       @ [ "generation", `Number (Int.to_string t.anchor.generation)
         ; "offset", `String (Float.to_string t.offset)
         ]
       @ Option.value_map t.trailing ~default:[] ~f:(fun last ->
         [ "trailing", `Object (occurrence last) ]))
  ;;

  let parse_occurrence fields ~generation =
    let open Result.Let_syntax in
    let%bind id = J.required_as fields "id" P.History.Id.of_json in
    let%map content_revision =
      J.required_as fields "revision" P.History.Content_revision.of_json
    in
    { P.History.Window_request.id; content_revision; generation }
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = J.fields json in
    let%bind () =
      J.check_allowed_fields
        fields
        ~allowed:[ "id"; "revision"; "generation"; "offset"; "trailing" ]
    in
    let%bind generation =
      J.required_as fields "generation" (J.bounded_int ~min:0 ~max:Int.max_value)
    in
    let%bind offset = J.required_as fields "offset" J.string in
    let%bind anchor = parse_occurrence fields ~generation in
    let%bind trailing =
      J.optional_as fields "trailing" (fun json ->
        let%bind fields = J.fields json in
        let%bind () = J.check_allowed_fields fields ~allowed:[ "id"; "revision" ] in
        parse_occurrence fields ~generation)
    in
    Option.try_with (fun () -> Float.of_string offset)
    |> Option.bind ~f:(fun offset -> create ?trailing anchor ~offset)
    |> Result.of_option ~error:(invalid ())
  ;;
end

module Payload = struct
  type t =
    { text : string
    ; selection : Selection.t
    ; bookmark : Bookmark.t option
    }

  let text t = t.text
  let selection t = t.selection
  let bookmark t = t.bookmark
  let maximum_text_bytes = 256 * 1024
  let maximum_header_bytes = 4096
  let kind = "ochat.desktop.conversation_draft"

  let limits =
    Document_schema.Limits.create
      ~max_bytes:maximum_header_bytes
      ~max_depth:6
      ~max_fields:16
      ~max_nodes:24
    |> Result.map_error ~f:(fun _ -> "Invalid Conversation draft header bounds")
    |> Result.ok_or_failwith
  ;;

  let create ~text ~selection ~bookmark =
    if
      String.is_empty text
      || String.length text > maximum_text_bytes
      || Result.is_error (Gpuio.Text_input.validate_text ~mode:Multiline text)
      || Result.is_error (Selection.validate selection ~text)
    then Error (invalid ())
    else Ok { text; selection; bookmark }
  ;;

  let encode t =
    let fields =
      [ "anchor", `Number (Int.to_string (Selection.anchor t.selection))
      ; "head", `Number (Int.to_string (Selection.head t.selection))
      ]
      @ Option.value_map t.bookmark ~default:[] ~f:(fun bookmark ->
        [ "bookmark", Bookmark.to_json bookmark ])
    in
    Document.create ~limits ~kind ~version:1 ~payload:(`Object fields)
    |> Result.map ~f:(fun document -> Document.to_string document ^ "\n" ^ t.text)
    |> Result.map_error ~f:(fun _ -> invalid ())
  ;;

  let decode bytes =
    let open Result.Let_syntax in
    let%bind header, text =
      if String.length bytes > maximum_header_bytes + 1 + maximum_text_bytes
      then Error (invalid ())
      else String.lsplit2 bytes ~on:'\n' |> Result.of_option ~error:(invalid ())
    in
    let%bind document =
      Document.decode ~limits header |> Result.map_error ~f:(fun _ -> invalid ())
    in
    if
      (not (String.equal (Document.kind document) kind))
      || Document.version document <> 1
      || not (List.is_empty (Document.required_semantics document))
    then Error (invalid ())
    else (
      let%bind fields = J.fields (Document.payload document) in
      let%bind () =
        J.check_allowed_fields fields ~allowed:[ "anchor"; "head"; "bookmark" ]
      in
      let offset name =
        J.required_as fields name (J.bounded_int ~min:0 ~max:maximum_text_bytes)
      in
      let%bind anchor = offset "anchor" in
      let%bind head = offset "head" in
      let%bind bookmark = J.optional_as fields "bookmark" Bookmark.of_json in
      let%bind selection =
        Selection.create ~anchor ~head |> Result.map_error ~f:(fun _ -> invalid ())
      in
      create ~text ~selection ~bookmark)
  ;;
end

let key session =
  Desktop_route_checkpoint.encode (Conversation session)
  |> Result.map ~f:(fun bytes ->
    Checkpoint.Key.conversation ~identity:(Bytes.to_string bytes))
  |> Result.map_error ~f:(fun _ -> invalid ())
;;

let unavailable = "Conversation drafts could not be verified. OChat is still open."
let composing = "Finish composing your message before quitting."

let load store (owner : Entry.authority) entry ~still_mounted =
  let current () = still_mounted () && owner.current () in
  let checked () = current () && owner.check () && current () in
  if not (checked ())
  then None
  else (
    let result =
      match Checkpoint.observe store owner.key with
      | Error _ -> Some (Entry.Unavailable, None)
      | Ok None -> Some (Entry.Known None, None)
      | Ok (Some revision) ->
        if not (checked ())
        then None
        else (
          match Checkpoint.read store owner.key revision with
          | Error _ -> Some (Entry.Known (Some revision), None)
          | Ok bytes ->
            let payload = Result.ok (Payload.decode bytes) in
            Some (Entry.Known (Some revision), payload))
    in
    if
      (not (checked ()))
      || not (Option.exists (Entry.authority entry) ~f:(phys_equal owner))
    then None
    else result)
;;

let retire_before_send store entry ~still_current =
  match Entry.authority entry, Entry.checkpoint entry with
  | Some owner, Entry.Known (Some revision) ->
    let current () = still_current () && owner.current () in
    if not (current () && owner.check () && current ())
    then Error unavailable
    else (
      let retire () =
        match Checkpoint.observe store owner.key with
        | Ok None -> Ok ()
        | Ok (Some actual) when Checkpoint.equal_revision actual revision ->
          Checkpoint.apply
            store
            [ Discard { key = owner.key; previous = Some revision } ]
            ~still_current:current
        | Ok (Some _) -> Error Checkpoint.Changed
        | Error _ as error -> error
      in
      match retire () with
      | Error _ -> Error unavailable
      | Ok () ->
        if current ()
        then (
          Entry.set_checkpoint entry (Entry.Known None);
          Ok ())
        else Error unavailable)
  | _ -> if Entry.restored entry then Error unavailable else Ok ()
;;

type plan =
  { changes : Checkpoint.change list
  ; still_current : unit -> bool
  }

let changes t = t.changes
let still_current t = t.still_current

let discard_for_quit store entry (owner : Entry.authority) =
  (* Explicit Discard needs no live runtime. Retire only a predecessor delivered
     to this editor, or fence an absent record against stale Quit reviews. *)
  let restored = Entry.restored_revision entry in
  match Checkpoint.observe store owner.key with
  | Ok None -> Ok (Some (Checkpoint.Discard { key = owner.key; previous = None }))
  | Ok (Some revision as previous)
    when Option.exists restored ~f:(Checkpoint.equal_revision revision) ->
    Ok (Some (Checkpoint.Discard { key = owner.key; previous }))
  | Ok (Some _) -> Ok None
  | Error _ -> Error unavailable
;;

let plan_quit drafts store ~keep =
  let open Result.Let_syntax in
  let entries = Desktop_drafts.entries drafts in
  let stable = List.map entries ~f:Entry.unchanged in
  let prepared =
    Result.all
      (List.map entries ~f:(fun entry ->
         let text = Entry.text entry in
         if Entry.preedit entry
         then Error composing
         else if keep && Entry.has_unkept_edit entry
         then
           Error
             "Finish or close the history or queued message edit before keeping drafts."
         else if String.is_empty text && not (Entry.has_cleared_restored_draft entry)
         then Ok None
         else (
           match Entry.authority entry, Entry.checkpoint entry with
           | None, _ ->
             if keep && not (String.is_empty text) then Error unavailable else Ok None
           | Some owner, _ when not keep ->
             let%map change = discard_for_quit store entry owner in
             Option.map change ~f:(fun change -> change, Fn.const true)
           | Some owner, checkpoint ->
             let previous () =
               match checkpoint with
               | Entry.Known revision -> Ok revision
               | Pending | Unavailable ->
                 Checkpoint.observe store owner.key
                 |> Result.map_error ~f:(fun _ -> unavailable)
             in
             let unsent = (not (String.is_empty text)) && owner.unsent () in
             let change =
               if
                 (not unsent)
                 &&
                 match checkpoint with
                 | Known None -> true
                 | _ -> false
               then Ok None
               else if not (owner.current () && owner.check () && owner.current ())
               then Error unavailable
               else (
                 let%bind previous = previous () in
                 if not unsent
                 then
                   Ok
                     (Option.map previous ~f:(fun revision ->
                        ( Checkpoint.Discard { key = owner.key; previous = Some revision }
                        , owner.current )))
                 else (
                   let%bind selection =
                     Entry.selection entry |> Result.of_option ~error:unavailable
                   in
                   let bookmark =
                     Option.bind
                       (Entry.bookmark entry)
                       ~f:(fun { anchor; offset; trailing } ->
                         Bookmark.create ?trailing anchor ~offset)
                   in
                   let%map contents =
                     Payload.create ~text ~selection ~bookmark
                     |> Result.bind ~f:Payload.encode
                     |> Result.map_error ~f:(fun _ -> unavailable)
                   in
                   Some
                     ( Checkpoint.Keep { key = owner.key; previous; contents }
                     , fun () -> owner.current () && owner.unsent () )))
             in
             change)))
  in
  let%bind prepared = prepared in
  let prepared = List.filter_opt prepared in
  let still_current () =
    List.equal phys_equal entries (Desktop_drafts.entries drafts)
    && List.for_all stable ~f:(fun same -> same ())
    && List.for_all prepared ~f:(fun (_, current) -> current ())
  in
  if still_current ()
  then Ok { changes = List.map prepared ~f:fst; still_current }
  else Error unavailable
;;
