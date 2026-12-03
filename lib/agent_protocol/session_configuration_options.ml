open! Core
module Error = Protocol_error
module J = Json_codec

let feature = "sessions.configuration_options.v1"
let maximum_choices = 16
let invalid = Error.invalid_request
let int n = `Number (Int.to_string n)
let int64 n = `Number (Int64.to_string n)
let generation = J.bounded_int ~min:0 ~max:Int.max_value
let revision = J.bounded_int64 ~min:0L ~max:Int64.max_value

module Choice = struct
  type effort =
    | No_reasoning
    | Minimal
    | Low
    | Medium
    | High
    | Extra_high
  [@@deriving compare, equal, sexp]

  type summary =
    | Absent
    | Null
    | Auto
    | Concise
    | Detailed
  [@@deriving compare, equal, sexp]

  type t =
    { model : string
    ; effort : effort option
    ; summary : summary
    }
  [@@deriving compare, equal, sexp]

  let create ~model ?effort () =
    let valid_character = function
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '-' | ':' -> true
      | _ -> false
    in
    if
      String.is_empty model
      || String.length model > 128
      || not (String.for_all model ~f:valid_character)
    then Error (invalid "invalid declared model identifier")
    else Ok { model; effort; summary = Absent }
  ;;

  let model t = t.model
  let effort t = t.effort

  let effort_name = function
    | No_reasoning -> "none"
    | Minimal -> "minimal"
    | Low -> "low"
    | Medium -> "medium"
    | High -> "high"
    | Extra_high -> "xhigh"
  ;;

  let effort_of_json =
    J.enum
      ~name:"reasoning effort"
      [ "none", No_reasoning
      ; "minimal", Minimal
      ; "low", Low
      ; "medium", Medium
      ; "high", High
      ; "xhigh", Extra_high
      ]
  ;;

  let effort_of_string text = effort_of_json (`String text)

  let summary_to_json = function
    | Absent -> None
    | Null -> Some `Null
    | Auto -> Some (`String "auto")
    | Concise -> Some (`String "concise")
    | Detailed -> Some (`String "detailed")
  ;;

  let summary_of_json = function
    | None -> Ok Absent
    | Some `Null -> Ok Null
    | Some json ->
      J.enum
        ~name:"reasoning summary"
        [ "auto", Auto; "concise", Concise; "detailed", Detailed ]
        json
  ;;

  let summary_field t =
    Option.to_list (Option.map (summary_to_json t.summary) ~f:(fun v -> "summary", v))
  ;;

  let to_json t =
    `Object
      ([ "model", `String t.model ]
       @ Option.to_list
           (Option.map t.effort ~f:(fun effort -> "effort", `String (effort_name effort)))
       @ summary_field t)
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = J.fields json in
    let%bind model = J.required_as fields "model" J.string in
    let%bind effort = J.optional_as fields "effort" effort_of_json in
    let%bind summary = summary_of_json (J.optional fields "summary") in
    let%bind choice = create ~model ?effort () in
    if Option.is_none effort && not (equal_summary summary Absent)
    then Error (invalid "reasoning summary requires a declared effort")
    else Ok { choice with summary }
  ;;

  let t_of_sexp sexp =
    match of_json (Jsonaf.t_of_sexp sexp) with
    | Ok choice -> choice
    | Error _ -> Sexplib.Conv.of_sexp_error "invalid configuration choice" sexp
  ;;

  let sexp_of_t t = Jsonaf.sexp_of_t (to_json t)

  let retain_reasoning t ~settings =
    let module Setting = Inference.Request.Setting in
    let open Result.Let_syntax in
    match t.effort with
    | None -> Ok t
    | Some _ ->
      (match
         List.find settings ~f:(fun setting ->
           String.equal (Setting.name setting) "reasoning")
       with
       | None -> Ok t
       | Some setting ->
         (match Setting.value setting with
          | Absent | Null -> Ok t
          | Value json ->
            let%bind fields = J.fields json in
            if
              List.exists (J.to_alist fields) ~f:(fun (key, _) ->
                not (String.equal key "effort" || String.equal key "summary"))
            then Error (invalid "current reasoning setting has unknown members")
            else (
              let%map summary = summary_of_json (J.optional fields "summary") in
              { t with summary })))
  ;;

  let patch t =
    let open Result.Let_syntax in
    let%bind settings =
      match t.effort with
      | None -> Ok []
      | Some effort ->
        Inference.Request.Setting.create
          ~name:"reasoning"
          ~value:
            (Value (`Object (("effort", `String (effort_name effort)) :: summary_field t)))
          ~provenance:Execution_override
          ~limits:Document_schema.Limits.default
        |> Result.map ~f:List.return
        |> Result.map_error ~f:(fun _ -> invalid "invalid reasoning setting")
    in
    Session_configuration.Patch.create ~model:t.model ~settings ()
  ;;
end

module Request = struct
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; generation : int
    ; revision : int64
    }
  [@@deriving sexp]

  let to_json t =
    `Object
      [ "session_id", Id.Session.to_json t.session_id
      ; "attachment_id", Id.Attachment.to_json t.attachment_id
      ; "generation", int t.generation
      ; "revision", int64 t.revision
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = J.fields json in
    let%bind session_id = J.required_as fields "session_id" Id.Session.of_json in
    let%bind attachment_id = J.required_as fields "attachment_id" Id.Attachment.of_json in
    let%bind generation = J.required_as fields "generation" generation in
    let%map revision = J.required_as fields "revision" revision in
    { session_id; attachment_id; generation; revision }
  ;;
end

type readiness =
  | Unknown
  | Configured
  | Action_required
  | Unavailable
[@@deriving equal, sexp]

let readiness_name = function
  | Unknown -> "unknown"
  | Configured -> "configured"
  | Action_required -> "action_required"
  | Unavailable -> "unavailable"
;;

let readiness_of_json =
  J.enum
    ~name:"provider readiness"
    [ "unknown", Unknown
    ; "configured", Configured
    ; "action_required", Action_required
    ; "unavailable", Unavailable
    ]
;;

type t =
  { generation : int
  ; revision : int64
  ; choices : Choice.t list option
  ; readiness : readiness
  }
[@@deriving sexp]

let create ~generation ~revision ~choices ~readiness =
  if
    generation < 0
    || Int64.(revision < 0L)
    || Option.exists choices ~f:(fun rows ->
      List.length rows > maximum_choices || List.contains_dup rows ~compare:Choice.compare)
  then Error (invalid "invalid configuration options basis or choices")
  else Ok { generation; revision; choices; readiness }
;;

let to_json t =
  `Object
    [ "generation", int t.generation
    ; "revision", int64 t.revision
    ; ( "choices"
      , Option.value_map t.choices ~default:`Null ~f:(fun rows ->
          `Array (List.map rows ~f:Choice.to_json)) )
    ; "readiness", `String (readiness_name t.readiness)
    ]
;;

let of_json json =
  let open Result.Let_syntax in
  let%bind () = J.validate_limits ~max_depth:5 ~max_bytes:4096 json in
  let%bind fields = J.fields json in
  let%bind generation = J.required_as fields "generation" generation in
  let%bind revision = J.required_as fields "revision" revision in
  let%bind choices =
    J.required_as fields "choices" (function
      | `Null -> Ok None
      | rows -> J.list Choice.of_json rows |> Result.map ~f:Option.some)
  in
  let%bind readiness = J.required_as fields "readiness" readiness_of_json in
  create ~generation ~revision ~choices ~readiness
;;

let t_of_sexp sexp =
  match of_json (Jsonaf.t_of_sexp sexp) with
  | Ok value -> value
  | Error _ -> Sexplib.Conv.of_sexp_error "invalid configuration options" sexp
;;

let sexp_of_t t = Jsonaf.sexp_of_t (to_json t)
