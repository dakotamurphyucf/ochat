open! Core
module A = Agent_protocol.Authoring
module Input = Chatmd_parser_input
module Target = A.Analysis.Target
module Digest = Chatml_source.Digest

type declaration =
  { script_id : string
  ; target : Target.selector
  ; range : Input.Range.t
  ; fingerprint : Digest.t
  ; external_source : bool
  }

type t = declaration list

type selection =
  | At_caret of int
  | Named of string
  | External_at of int
  | External_named of string

type unavailable =
  | Unavailable_inventory
  | No_declaration
  | Ambiguous_declaration
  | No_external_source

let message = function
  | Unavailable_inventory ->
    "The current ChatMD does not have a readable script inventory."
  | No_declaration ->
    "Place the caret in a ChatMD script or choose a script in Assistance."
  | Ambiguous_declaration -> "More than one ChatMD script matches this selection."
  | No_external_source -> "The selected ChatMD script has no external source."
;;

let unavailable_error reason =
  let message = message reason in
  Agent_protocol.Error.create Invalid_request ~message ~retryable:false ()
;;

let unavailable_message (error : Agent_protocol.Error.t) =
  List.find_map
    [ Unavailable_inventory; No_declaration; Ambiguous_declaration; No_external_source ]
    ~f:(fun reason ->
      let expected = message reason in
      Option.some_if (String.equal error.message expected) expected)
;;

let script_id t = t.script_id
let target t = t.target
let is_external t = t.external_source

let declarations t =
  let counts =
    List.map t ~f:(fun row -> row.script_id, ()) |> String.Map.of_alist_multi
  in
  List.filter t ~f:(fun row -> List.length (Map.find_exn counts row.script_id) = 1)
;;

let sole_declaration = function
  | [ declaration ] -> Some declaration
  | _ -> None
;;

let attribute attributes name =
  match List.filter attributes ~f:(fun (key, _) -> String.equal key name) with
  | [] -> Ok None
  | [ (_, Some value) ] -> Ok (Some value)
  | _ -> Error Unavailable_inventory
;;

let declaration ~fingerprint node attributes =
  let open Result.Let_syntax in
  let%bind id = attribute attributes "id" in
  let%bind kind = attribute attributes "kind" in
  let%bind src = attribute attributes "src" in
  let%bind script_id =
    match id, kind with
    | Some value, _ when not (String.is_empty (String.strip value)) -> Ok value
    | None, Some "moderator" -> Ok "main"
    | _ -> Error Unavailable_inventory
  in
  let%bind target =
    Target.selected_script script_id
    |> Result.map_error ~f:(fun _ -> Unavailable_inventory)
  in
  let%map range =
    Result.of_option (Chatmd_located_ast.range node) ~error:Unavailable_inventory
  in
  { script_id; target; range; fingerprint; external_source = Option.is_some src }
;;

let parse ~path ~contents =
  let exception Bounded_parse in
  let checkpoint = Eio.Fiber.check in
  let limits =
    Chatmd_owned_parser.Limits.create
      ~max_input_bytes:(256 * 1024)
      ~max_parse_calls:1
      ~max_tokens:32_768
      ~max_depth:64
    |> Or_error.ok_exn
  in
  let parser =
    Chatmd_owned_parser.create
      limits
      ~on_limit:(fun () -> raise_notrace Bounded_parse)
      ~lexer_error_exn:(fun _ -> Bounded_parse)
      ~checkpoint
  in
  try
    let open Result.Let_syntax in
    let input =
      Chatmd_owned_parser.input
        parser
        ~role:Root
        ~path
        ~authored:contents
        ~effective:contents
    in
    let%bind nodes =
      Chatmd_owned_parser.parse_result parser input
      |> Result.map_error ~f:(fun _ -> Unavailable_inventory)
    in
    let%bind fingerprint =
      Input.identity_digest input ~checkpoint
      |> Digest.of_hex
      |> Result.map_error ~f:(fun _ -> Unavailable_inventory)
    in
    let%map _, reversed =
      List.fold_result nodes ~init:(0, []) ~f:(fun (count, reversed) node ->
        checkpoint ();
        match Chatmd_located_ast.node node with
        | Element (Script, _, _) when count = 128 -> Error Unavailable_inventory
        | Element (Script, attributes, _) ->
          let candidate = Result.ok (declaration ~fingerprint node attributes) in
          Ok
            ( count + 1
            , Option.fold candidate ~init:reversed ~f:(fun rows row -> row :: rows) )
        | Element _ | Text _ -> Ok (count, reversed))
    in
    List.rev reversed
  with
  | Bounded_parse -> Error Unavailable_inventory
;;

let select t selection =
  let within point t =
    Input.Range.start_byte t.range <= point && point < Input.Range.end_byte t.range
  in
  let candidates =
    match selection with
    | At_caret point | External_at point -> List.filter t ~f:(within point)
    | Named id | External_named id ->
      List.filter t ~f:(fun declaration -> String.equal id declaration.script_id)
  in
  match candidates with
  | [] -> Error No_declaration
  | [ declaration ]
    when List.count t ~f:(fun candidate ->
           String.equal declaration.script_id candidate.script_id)
         = 1 ->
    (match selection with
     | (External_at _ | External_named _) when not declaration.external_source ->
       Error No_external_source
     | At_caret _ | Named _ | External_at _ | External_named _ -> Ok declaration)
  | _ -> Error Ambiguous_declaration
;;

let admits t ~document stamp =
  A.Source.equal document (Target.document_source stamp)
  && String.equal t.script_id (Target.script_id stamp)
  && Digest.equal t.fingerprint (Target.parser_root_fingerprint stamp)
  && Digest.equal t.fingerprint (Target.declaration_input_fingerprint stamp)
  && Int.equal
       (Input.effective_byte_length (Input.Range.input t.range))
       (Target.declaration_input_byte_length stamp)
  && Int.equal (Input.Range.start_byte t.range) (Target.declaration_start_byte stamp)
  && Int.equal (Input.Range.end_byte t.range) (Target.declaration_end_byte stamp)
;;
