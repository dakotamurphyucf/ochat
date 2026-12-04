open! Core
module Protocol = Agent_protocol
module Public = Protocol.Public.History
module Payload = History_entry.Payload
module Semantic = Payload.Semantic

let saved_user_text (entry : Public.t) =
  let module Visible = Public.Visible in
  let open Option.Let_syntax in
  let%bind parts =
    match entry.provenance, entry.body with
    | Canonical, Full payload ->
      Protocol.History_edit.plain_user_parts payload ~provenance:entry.provenance
    | ( Canonical
      , Visible
          (Message
             { form = Input; role = User; content = _ :: _ as parts; phase = Absent }) )
      ->
      List.map parts ~f:(function
        | Visible.Text text -> Some text
        | Refusal _ | Image _ | Redacted_part _ -> None)
      |> Option.all
    | _ -> None
  in
  let text = String.concat parts in
  let%bind () = Gpuio.Text_input.validate_text ~mode:Multiline text |> Result.ok in
  Option.some_if (not (String.is_empty text)) text
;;

module Tool = Protocol.Activity.Tool
module Live = Agent_client.Live_projection

type body =
  | Text of string
  | Unavailable of string

type tool_status =
  | Awaiting_result
  | Running
  | Result_received
  | Returned
  | Failed
  | Cancelled
  | Outcome_unavailable

type tool =
  { name : string
  ; arguments : string option
  ; results : body list
  ; status : tool_status
  }

type content =
  | Message of
      { author : Payload.Role.t
      ; parts : body list
      ; edited : bool
      ; incomplete : bool
      }
  | Tool of tool
  | Notice of string

type row =
  { key : string
  ; content : content
  }

let history_id = Protocol.History.Id.to_string

let scoped_key prefix sexp =
  let encoded = Sexp.to_string_mach sexp in
  prefix ^ Digestif.SHA256.(to_hex (digest_string encoded))
;;

let history_key id = scoped_key "history-" (Protocol.History.Id.sexp_of_t id)

let content_part : Payload.Content.t -> body = function
  | Text { text; _ } | Refusal text -> Text text
  | Image _ -> Unavailable "Image preview unavailable"
  | Unknown _ -> Unavailable "Unsupported message content"
;;

let output : Payload.Output.t -> body list = function
  | Text value -> [ Text value ]
  | Content parts -> List.map parts ~f:content_part
;;

let summary parts = List.map parts ~f:(fun part -> Text part)

let visible_part : Public.Visible.part -> body = function
  | Text text | Refusal text -> Text text
  | Image _ -> Unavailable "Image preview unavailable"
  | Redacted_part _ -> Unavailable "Content withheld"
;;

let semantic payload = Semantic.view (Payload.semantic payload)

let activity_tool ~terminal (activity : Tool.summary) =
  let name, arguments =
    match activity.descriptor with
    | Some descriptor -> descriptor.name, Some descriptor.input
    | None -> "Tool call", None
  in
  let status, result =
    match activity.state with
    | Running -> (if terminal then Outcome_unavailable else Running), []
    | Finished { outcome; output = value } ->
      let status =
        match outcome with
        | Returned -> Returned
        | Raised -> Failed
        | Cancelled -> Cancelled
      in
      status, Option.value_map value ~default:[] ~f:output
  in
  let channels =
    List.filter_map activity.channels ~f:(fun channel ->
      match channel.channel with
      | Stdout | Stderr ->
        if channel.complete
        then Some [ Text channel.text ]
        else Some [ Unavailable "Earlier tool output unavailable"; Text channel.text ]
      | Assistant | Reasoning | Activity -> None)
    |> List.concat
  in
  { name; arguments; results = result @ channels; status }
;;

let full ~edited payload =
  match semantic payload with
  | Message { role; content; _ } ->
    Message
      { author = role
      ; parts = List.map content ~f:content_part
      ; edited
      ; incomplete = false
      }
  | Call { name; input_bytes; _ } ->
    Tool { name; arguments = Some input_bytes; results = []; status = Awaiting_result }
  | Result { output = value; _ } ->
    Tool
      { name = "Tool result"
      ; arguments = None
      ; results = output value
      ; status = Result_received
      }
  | Reasoning { readable_summary } ->
    Message
      { author = Assistant; parts = summary readable_summary; edited; incomplete = false }
  | Unknown _ -> Notice "Unsupported transcript entry"
;;

let window_row entry =
  let edited =
    not
      (Protocol.History.Content_revision.equal
         entry.Public.content_revision
         Protocol.History.Content_revision.zero)
  in
  match entry.body with
  | Full payload -> full ~edited payload
  | Visible (Message { role; content; _ }) ->
    Message
      { author = role
      ; parts = List.map content ~f:visible_part
      ; edited
      ; incomplete = false
      }
  | Visible (Reasoning { readable_summary }) ->
    Message
      { author = Assistant; parts = summary readable_summary; edited; incomplete = false }
  | Redacted _ -> Notice "Entry withheld by the host"
  | Oversized { encoded_bytes } ->
    Notice (sprintf "Entry exceeds the current history window (%d bytes)." encoded_bytes)
;;

let draft_row (item : Transcript.Draft.item_view) =
  let descriptor = item.descriptor in
  match item.state with
  | Finalized entry -> Some (full ~edited:false (History_entry.payload entry))
  | Partial partial ->
    (match descriptor.header with
     | Some (Message author) ->
       let parts =
         List.filter_map partial.parts ~f:(fun part ->
           match part.descriptor.kind with
           | Text | Refusal -> Option.map part.text ~f:(fun text -> Text text.value)
           | Image | Reasoning_summary | Reasoning_text | Unknown _ -> None)
       in
       if List.is_empty parts
       then None
       else
         Some
           (Message
              { author
              ; parts
              ; edited = false
              ; incomplete =
                  (match partial.completeness with
                   | Missing_prefix -> true
                   | Prefix_observed -> false)
              })
     | Some (Call _ | Result _ | Reasoning | Unknown _) | None -> None)
;;

let rows (window : Public.Window.t) ~live =
  let operation_views, activities =
    match live with
    | None -> [], []
    | Some live ->
      let operations = Live.operations live in
      let active = List.concat_map operations ~f:(fun current -> current.activities) in
      let activities =
        match Live.terminal_view live with
        | None -> List.map active ~f:(fun summary -> false, summary)
        | Some terminal ->
          List.map terminal.activities ~f:(fun summary -> true, summary)
          @ List.map active ~f:(fun summary -> false, summary)
      in
      operations, activities
  in
  let canonical_ids, call_ids, related_results =
    List.fold
      window.entries
      ~init:(String.Set.empty, String.Set.empty, String.Map.empty)
      ~f:(fun (ids, calls, results) entry ->
        let id = history_id entry.id in
        let ids = Set.add ids id in
        match Option.map (Public.full_payload entry) ~f:semantic with
        | Some (Call _) -> ids, Set.add calls id, results
        | Some (Result { relation = Bound parent; output = value; _ }) ->
          ( ids
          , calls
          , Map.update results (history_id parent) ~f:(fun rest ->
              output value :: Option.value rest ~default:[]) )
        | Some (Message _ | Result { relation = Unresolved; _ } | Reasoning _ | Unknown _)
        | None -> ids, calls, results)
  in
  let by_call, live_tools, identified_tools =
    List.fold
      activities
      ~init:(String.Map.empty, [], String.Set.empty)
      ~f:(fun (by_call, standalone, identified_tools) (terminal, activity) ->
        let tool = activity_tool ~terminal activity in
        let canonical =
          Option.bind activity.descriptor ~f:(fun descriptor -> descriptor.call_entry_id)
        in
        match canonical with
        | Some id when Set.mem call_ids (history_id id) ->
          Map.set by_call ~key:(history_id id) ~data:tool, standalone, identified_tools
        | Some id when Set.mem canonical_ids (history_id id) ->
          (* A withheld or oversized canonical identity may not be reopened by
             supplementary observations for the same occurrence. *)
          by_call, standalone, identified_tools
        | _ ->
          let key =
            Option.value_map
              canonical
              ~f:history_key
              ~default:
                (scoped_key "activity-" (Protocol.Activity.Key.sexp_of_t activity.key))
          in
          ( by_call
          , { key; content = Tool tool } :: standalone
          , Option.fold canonical ~init:identified_tools ~f:(fun known id ->
              Set.add known (history_id id)) ))
  in
  let canonical =
    List.filter_map window.entries ~f:(fun entry ->
      let id = history_id entry.id in
      match Option.map (Public.full_payload entry) ~f:semantic with
      | Some (Result { relation = Bound parent; _ })
        when Set.mem call_ids (history_id parent) -> None
      | Some (Call _) ->
        let content =
          match window_row entry with
          | Tool tool ->
            let retained = Map.find related_results id in
            let observed = Map.find by_call id |> Option.value ~default:tool in
            let status =
              match observed.status with
              | (Awaiting_result | Running | Outcome_unavailable)
                when Option.is_some retained -> Result_received
              | status -> status
            in
            let results =
              Option.value_map retained ~default:observed.results ~f:(fun body ->
                List.concat (List.rev body))
            in
            Tool { tool with status; results }
          | content -> content
        in
        Some { key = history_key entry.id; content }
      | _ -> Some { key = history_key entry.id; content = window_row entry })
  in
  let draft =
    List.concat_map operation_views ~f:(fun current ->
      Transcript.Draft.items current.drafts)
    |> List.filter_map ~f:(fun item ->
      let descriptor = item.descriptor in
      if
        match descriptor.scope.relation with
        | Nested _ -> true
        | Root ->
          Option.exists descriptor.entry_id ~f:(fun id ->
            Set.mem canonical_ids (history_id id)
            || Set.mem identified_tools (history_id id))
      then None
      else
        Option.map (draft_row item) ~f:(fun content ->
          { key =
              Option.value_map
                descriptor.entry_id
                ~f:history_key
                ~default:
                  (scoped_key
                     "draft-"
                     (Transcript.Item.Key.sexp_of_t (Transcript.Item.key descriptor)))
          ; content
          }))
  in
  let unique =
    List.stable_dedup
      (List.take draft 24 @ List.take (List.rev live_tools) 24)
      ~compare:(fun left right -> String.compare left.key right.key)
  in
  canonical @ unique
;;
