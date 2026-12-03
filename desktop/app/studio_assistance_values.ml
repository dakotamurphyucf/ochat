open! Core
module A = Agent_protocol.Authoring
module Suggestions = A.Assistance.Assistance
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

let candidate ~source suggestion =
  let module S = Suggestions.Suggestion in
  let module Range = Suggestions.Range in
  let open Option.Let_syntax in
  let range = S.replace suggestion in
  let%bind () = Option.some_if (A.Source.equal (Range.source range) source) () in
  let byte_start = Range.start_byte range in
  let byte_end = Range.end_byte range in
  let%bind replacement =
    Value.Contents.of_string (S.insert_text suggestion) |> Result.ok
  in
  let%bind edit = Value.Edit.create ~byte_start ~byte_end ~replacement |> Result.ok in
  let cursor = byte_start + String.length (S.insert_text suggestion) in
  let%bind selection =
    Gpuio.Text_input.Selection.create ~anchor:cursor ~head:cursor |> Result.ok
  in
  let name = S.label suggestion in
  let label = name ^ "  ·  " ^ evidence (S.evidence suggestion) in
  let make label = Completion.Candidate.create ~label ~edit ~selection |> Result.ok in
  match make label with
  | Some value -> Some value
  | None -> make name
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
      let candidates = List.filter_map items ~f:(candidate ~source) in
      let rec fit count accepted = function
        | item :: rest when count < Completion.Batch.max_candidates ->
          (match Completion.Batch.create (List.rev (item :: accepted)) with
           | Ok _ -> fit (count + 1) (item :: accepted) rest
           | Error _ -> List.rev accepted)
        | _ -> List.rev accepted
      in
      (match Completion.Batch.create (fit 0 [] candidates) with
       | Ok batch -> Candidates batch
       | Error _ -> Unavailable))
;;

let information ~environment display =
  let module D = A.Analysis.Query.Display in
  let detail =
    match D.completeness display with
    | Complete -> "Checked"
    | Truncated _ -> "Checked · Display shortened"
  in
  let footer = detail ^ " · " ^ environment in
  let open Option.Let_syntax in
  match D.kind display with
  | Type ->
    let%map hover =
      Information.Hover.create ~text:(D.text display ^ "\n" ^ footer) |> Result.ok
    in
    Information.Hover hover
  | Signature ->
    let%bind signature =
      Information.Signature.create
        ~label:(D.text display)
        ~parameters:[]
        ~documentation:footer
        ()
      |> Result.ok
    in
    let%map signatures =
      Information.Signatures.create ~signatures:[ signature ] ~active_signature:0 ()
      |> Result.ok
    in
    Information.Signature_help signatures
;;
