open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_repl_wire
module Reply = Wire.Submission
module Summary = Reply.Summary

module Task = struct
  type t =
    { reference : string
    ; key : Protocol.Idempotency_key.t
    ; position : int
    ; number : int
    }

  let reference t = t.reference
  let label t = sprintf "Task %d" t.number

  let equal t other =
    Protocol.Idempotency_key.equal t.key other.key
    && Int.equal t.position other.position
    && String.equal t.reference other.reference
  ;;
end

module Output = struct
  type t =
    | Value of
        { typ : string option
        ; value : string option
        ; annotations : string
        }
    | Message of string

  let text = function
    | Message text -> text
    | Value { typ; value; annotations } ->
      let result =
        match typ, value with
        | Some typ, Some value -> sprintf "– : %s = %s" typ value
        | Some typ, None -> "– : " ^ typ
        | None, Some value -> value
        | None, None -> "Statement completed"
      in
      result ^ annotations
  ;;
end

module Entry = struct
  type outcome =
    | Awaiting_more
    | Finished
    | Rejected
    | Stopped

  type t =
    { key : Protocol.Idempotency_key.t
    ; epoch : Wire.Wire_id.Epoch.t
    ; outcome : outcome
    ; source : string
    ; output : Output.t list
    ; tasks : Task.t list
    ; has_expression : bool
    }

  let key t = t.key
  let epoch t = t.epoch
  let outcome t = t.outcome
  let source t = t.source
  let output t = t.output
  let tasks t = t.tasks
  let can_inspect_expression t = t.has_expression
end

type t =
  { recent : Entry.t list
  ; discarded : int
  ; next_task : int
  }

let empty = { recent = []; discarded = 0; next_task = 1 }
let entries t = List.rev t.recent
let discarded t = t.discarded

let has_entry t entry =
  List.exists t.recent ~f:(fun row ->
    Protocol.Idempotency_key.equal (Entry.key row) (Entry.key entry))
;;

let has_task t task =
  List.exists t.recent ~f:(fun row -> List.exists (Entry.tasks row) ~f:(Task.equal task))
;;

let preview ?(max_bytes = 512) text =
  if String.length text <= max_bytes
  then text
  else if max_bytes < 3
  then String.prefix "..." (Int.max 0 max_bytes)
  else (
    let rec boundary byte =
      if byte = 0 || Char.to_int text.[byte] land 0xc0 <> 0x80
      then byte
      else boundary (byte - 1)
    in
    String.prefix text (boundary (max_bytes - 3)) ^ "…")
;;

let rendered value =
  let module Type = Reply.Rendered_type in
  let text = preview (Type.text value) in
  match Type.completeness value with
  | Complete -> text
  | Truncated _ -> text ^ " [type truncated]"
;;

let result_line summary =
  let typ = Option.map (Summary.expression_type summary) ~f:rendered in
  let value = Option.map (Summary.value_preview summary) ~f:preview in
  let annotations =
    List.filter_opt
      [ (if Summary.text_limited summary then Some "output limited" else None)
      ; (match Summary.task_retention summary with
         | Not_a_task | Retained -> None
         | Limit_reached -> Some "Task retention limit reached")
      ]
    |> List.map ~f:(fun annotation -> " · " ^ annotation)
    |> String.concat
  in
  match Summary.outcome summary with
  | Succeeded -> Output.Value { typ; value; annotations }
  | Failed kind ->
    let fallback =
      match kind with
      | Initializer -> "Initializer failed"
      | Runtime -> "Evaluation failed"
      | Budget -> "Evaluation limit reached"
    in
    let text =
      Option.value_map
        (Summary.diagnostic summary)
        ~default:fallback
        ~f:(fun diagnostic -> preview (Reply.Diagnostic.message diagnostic))
    in
    Message (text ^ annotations)
;;

let append t ~key ~source reply =
  let summaries = Reply.summaries reply in
  let task_references = Reply.task_references reply in
  let displayed = List.take summaries 4 in
  let tasks =
    List.filter task_references ~f:(fun reference -> String.length reference <= 1024)
    |> fun references ->
    List.take references 4
    |> List.mapi ~f:(fun position reference ->
      { Task.reference; key; position; number = t.next_task + position })
  in
  let outcome, status =
    match Reply.status reply with
    | Finished -> Entry.Finished, None
    | Need_more _ -> Awaiting_more, Some "Incomplete expression"
    | Rejected diagnostic ->
      Rejected, Some (preview (Reply.Diagnostic.message diagnostic))
    | Stopped diagnostic ->
      ( Stopped
      , Some
          (Option.value_map diagnostic ~default:"Statement stopped" ~f:(fun error ->
             preview (Reply.Diagnostic.message error))) )
  in
  let limit =
    match Reply.details reply with
    | Output_limited -> true
    | Available ->
      List.length summaries > List.length displayed
      || Reply.task_reference_count reply > List.length tasks
  in
  let output =
    List.map displayed ~f:result_line
    @ List.filter_opt
        [ Option.map status ~f:(fun text -> Output.Message text)
        ; (if limit
           then Some (Output.Message "Some results are unavailable here")
           else None)
        ]
  in
  let entry =
    { Entry.key
    ; epoch = Reply.epoch reply
    ; outcome
    ; source = preview ~max_bytes:2048 source
    ; output
    ; tasks
    ; has_expression =
        Option.exists (List.hd displayed) ~f:(fun summary ->
          Option.is_some (Summary.expression_type summary))
    }
  in
  { recent = List.take (entry :: t.recent) 24
  ; discarded = (t.discarded + if List.length t.recent = 24 then 1 else 0)
  ; next_task = t.next_task + List.length tasks
  }
;;
