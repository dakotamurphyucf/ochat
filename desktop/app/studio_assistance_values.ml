open! Core
module A = Agent_protocol.Authoring
module Suggestions = A.Assistance.Assistance
module Service = Studio_analysis_backend.Analysis_service.Assistance
module Completion = Gpuio.Editor_completion
module Information = Gpuio.Editor_information
module Value = Gpuio.Editor_document

type completions =
  | Candidates of Completion.Batch.t
  | Empty
  | Unavailable

let evidence = function
  | Suggestions.Suggestion.Lexical -> "Syntax only"
  | Parsed_document _ -> "Parsed document"
  | Parsed_project _ -> "Parsed Project"
  | Installed_builtin _ -> "Installed template"
  | Selected_catalog _ -> "Selected catalog"
  | Checked_template _ -> "Checked template"
  | Selected_tool _ -> "Selected tool"
  | Host_root _ -> "Authorized path"
;;

let candidate ~source ~owner ~byte_start ~byte_end ~name ~insert_text ~detail ~display =
  let open Option.Let_syntax in
  let%bind () = Option.some_if (A.Source.equal owner source) () in
  let%bind replacement = Value.Contents.of_string insert_text |> Result.ok in
  let%bind edit = Value.Edit.create ~byte_start ~byte_end ~replacement |> Result.ok in
  let cursor = byte_start + String.length insert_text in
  let%bind selection =
    Gpuio.Text_input.Selection.create ~anchor:cursor ~head:cursor |> Result.ok
  in
  let make detail =
    Completion.Candidate.create_with_detail ~label:name ~detail ~edit ~selection
    |> Result.ok
  in
  let with_display display = make (detail ^ " · " ^ display) in
  match Option.bind display ~f:with_display with
  | Some value -> Some value
  | None -> make detail
;;

let create_batch candidates =
  let rec fit count accepted = function
    | item :: rest when count < Completion.Batch.max_candidates ->
      (match Completion.Batch.create (List.rev (item :: accepted)) with
       | Ok _ -> fit (count + 1) (item :: accepted) rest
       | Error _ -> List.rev accepted)
    | _ -> List.rev accepted
  in
  match Completion.Batch.create (fit 0 [] candidates) with
  | Ok batch -> Candidates batch
  | Error _ -> Unavailable
;;

let suggestion_candidate ~source ~detail item =
  let module S = Suggestions.Suggestion in
  let module Range = Suggestions.Range in
  let range = S.replace item in
  candidate
    ~source
    ~owner:(Range.source range)
    ~byte_start:(Range.start_byte range)
    ~byte_end:(Range.end_byte range)
    ~name:(S.label item)
    ~insert_text:(S.insert_text item)
    ~detail
    ~display:None
;;

let completions ~source result =
  let module R = Suggestions.Result in
  if not (A.Source.equal source (Suggestions.Request.source (R.request result)))
  then Unavailable
  else (
    match R.items result, R.status result with
    | [], Complete -> Empty
    | [], (Unavailable _ | Truncated _) -> Unavailable
    | items, _ ->
      List.filter_map items ~f:(fun item ->
        let detail = evidence (Suggestions.Suggestion.evidence item) in
        suggestion_candidate ~source ~detail item)
      |> create_batch)
;;

let checked_template ~source (replacement : Service.template_replacement) item =
  let detail =
    match replacement with
    | Script_body -> "Checked template · Replaces the selected script body"
    | Project_entry -> "Checked template · Replaces the selected Project entry"
  in
  match suggestion_candidate ~source ~detail item with
  | Some row -> create_batch [ row ]
  | None -> Unavailable
;;

let members ~source values =
  match values with
  | [] -> Empty
  | values ->
    List.filter_map values ~f:(fun (value : Service.member) ->
      let kind = if value.provisional then "Provisional" else "Captured declaration" in
      let module Range = A.Analysis.Byte_range in
      candidate
        ~source
        ~owner:(Range.source value.replace)
        ~byte_start:(Range.start_byte value.replace)
        ~byte_end:(Range.end_byte value.replace)
        ~name:value.name
        ~insert_text:value.name
        ~detail:kind
        ~display:(Option.map value.display ~f:A.Analysis.Query.Display.text))
    |> create_batch
;;

type hover =
  { anchor : Gpuio.Editor_anchor.Target.t
  ; content : Information.t
  }

let hover ~source ~byte_offset ~occurrence ~environment ?script_id display =
  let module D = A.Analysis.Query.Display in
  let module Range = A.Analysis.Byte_range in
  let byte_start = Range.start_byte occurrence in
  let byte_end = Range.end_byte occurrence in
  let open Option.Let_syntax in
  let%bind () =
    Option.some_if
      (A.Source.equal source (Range.source occurrence)
       && byte_start <= byte_offset
       && byte_offset < byte_end)
      ()
  in
  let%bind range =
    Gpuio.Editor_assistance.Range.create ~byte_start ~byte_end |> Result.ok
  in
  let detail =
    match D.completeness display with
    | Complete -> "Checked"
    | Truncated _ -> "Checked · Display shortened"
  in
  let provenance =
    String.concat ~sep:" · " ((detail :: Option.to_list script_id) @ [ environment ])
  in
  let type_text = D.text display in
  let styled =
    Studio_source_highlighting.Source_highlights.hover_content ~type_text ~provenance
    |> Result.bind ~f:(Information.Hover.create_styled ~theme:Gpuio.Theme.default)
  in
  let%map hover =
    match styled with
    | Ok hover -> Some hover
    | Error _ ->
      Information.Hover.create ~text:(type_text ^ "\n" ^ provenance) |> Result.ok
  in
  { anchor = Range range; content = Hover hover }
;;
