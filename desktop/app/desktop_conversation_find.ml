open! Core
module P = Agent_protocol
module C = Agent_client
module Find = Ochat_desktop_conversation.Conversation_find
module Effect = Bonsai.Effect
module Position = P.History.Window_request

type page = C.Session_handle.history_page
type read = Position.subscribed_position -> (page, P.Error.t) result

type access =
  { projection : unit -> C.Projection.t option
  ; request :
      'a.
      still_current:(unit -> bool)
      -> (read -> ('a, P.Error.t) result)
      -> deliver:(('a, P.Error.t) result -> unit)
      -> unit
  ; reveal : P.History.Id.t -> unit
  ; begin_reading_find : unit -> unit
  ; restore_reading : unit -> unit
  ; end_reading_find : unit -> unit
  ; focus_composer : unit -> unit
  ; changed : unit -> unit
  }

type location =
  { page : page
  ; hit : Find.hit
  ; fragment : Find.fragment
  }

type progress =
  { next_page : Position.subscribed_position option
  ; remaining : Find.hit list
  ; examined : int
  ; omitted : bool
  ; total : int option
  }

type result =
  { progress : progress
  ; location : location option
  }

type frontier =
  { id : P.History.Id.t
  ; revision : P.History.Content_revision.t
  }
[@@deriving equal]

let frontier projection =
  let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
  Option.map (List.last fields.canonical_history.entries) ~f:(fun entry ->
    { id = entry.id; revision = entry.content_revision })
;;

type query =
  { input : string
  ; term : Find.Term.t
  ; basis : C.Projection.history_basis
  ; frontier : frontier option
  }

type display =
  | Prompt
  | Invalid_term of
      { input : string
      ; message : string
      }
  | Searching of query * location option
  | Matched of query * result
  | Retry of
      { input : string
      ; history_changed : bool
      }

type t =
  { mutable display : display option
  ; mutable pending : (query * progress) option
  ; mutable running : bool
  ; mutable focus_return : int
  ; mutable return_to_composer : bool
  ; mutable openings : int
  }

let create () =
  { display = None
  ; pending = None
  ; running = false
  ; focus_return = 0
  ; return_to_composer = false
  ; openings = 0
  }
;;

let start ?total () =
  { next_page = Some Latest; remaining = []; examined = 0; omitted = false; total }
;;

let stale () =
  P.Error.create
    Cursor_expired
    ~message:"The exact history result changed."
    ~retryable:true
    ()
;;

let advance ~read term progress =
  let open Result.Let_syntax in
  let locate hit remaining progress =
    let%bind page = read (Position.At hit.Find.anchor) in
    let%map fragment = Result.of_option (Find.resolve term hit page) ~error:(stale ()) in
    { progress = { progress with remaining }; location = Some { page; hit; fragment } }
  in
  let rec scan progress allowance =
    match progress.remaining, progress.next_page with
    | hit :: remaining, _ -> locate hit remaining progress
    | [], None -> Ok { progress; location = None }
    | [], Some _ when Int.equal allowance 0 -> Ok { progress; location = None }
    | [], Some position ->
      let%bind page = read position in
      let%bind next_page =
        if page.window.reached_start
        then Ok None
        else (
          match page.window.previous_cursor, position with
          | Some next, Continue previous when P.Page.Cursor.equal next previous ->
            Error (stale ())
          | Some next, _ -> Ok (Some (Position.Continue next))
          | None, _ -> Error (stale ()))
      in
      let found = Find.examine term page in
      let examined = progress.examined + List.length found.hits in
      let total = if Option.is_none next_page then Some examined else progress.total in
      scan
        { next_page
        ; remaining = found.hits
        ; examined
        ; omitted = progress.omitted || found.omitted
        ; total
        }
        (allowance - 1)
  in
  scan progress 3
;;

let discard t =
  t.display <- None;
  t.pending <- None
;;

let available access = Option.is_some (access.projection ())
let is_open t = Option.is_some t.display
let focus_return t = t.focus_return
let opening t = Option.map t.display ~f:(fun _ -> t.openings)

let query_matches projection query =
  (* The retained reading basis deliberately survives appends. Find also
     binds the latest canonical entry so counts and wrap cannot outlive them. *)
  C.Projection.same_history_basis projection query.basis
  && [%equal: frontier option] (frontier projection) query.frontier
;;

let basis_current access query =
  Option.exists (access.projection ()) ~f:(fun projection ->
    query_matches projection query)
;;

let query_owned t query =
  Option.exists t.display ~f:(function
    | Searching (current, _) | Matched (current, _) -> phys_equal current query
    | Prompt | Invalid_term _ | Retry _ -> false)
;;

let observe t access =
  match t.display with
  | Some _ when not (available access) ->
    discard t;
    access.end_reading_find ();
    access.changed ()
  | Some (Searching (query, _) | Matched (query, _)) when not (basis_current access query)
    ->
    t.display <- Some (Retry { input = query.input; history_changed = true });
    t.pending <- None;
    access.restore_reading ();
    access.changed ()
  | Some _ | None -> ()
;;

let rec pump t access =
  if not t.running
  then
    Option.iter t.pending ~f:(fun (query, progress) ->
      t.pending <- None;
      t.running <- true;
      let still_current () = query_owned t query && basis_current access query in
      let action (read : read) =
        let read position =
          let open Result.Let_syntax in
          if not (still_current ())
          then Error (stale ())
          else (
            let%bind page = read position in
            match access.projection () with
            | Some projection
              when still_current ()
                   && C.Projection.same_history_basis projection page.basis -> Ok page
            | _ -> Error (stale ()))
        in
        advance ~read query.term progress
      in
      access.request ~still_current action ~deliver:(fun outcome ->
        t.running <- false;
        if still_current ()
        then (
          match outcome with
          | Ok result ->
            let previous =
              match t.display with
              | Some (Searching (_, previous)) -> previous
              | Some _ | None -> None
            in
            let result =
              { result with location = Option.first_some result.location previous }
            in
            t.display <- Some (Matched (query, result));
            Option.iter result.location ~f:(fun location ->
              access.reveal location.hit.anchor.id)
          | Error error ->
            let history_changed = P.Error.equal_code error.code Cursor_expired in
            t.display <- Some (Retry { input = query.input; history_changed });
            access.restore_reading ());
        observe t access;
        access.changed ();
        pump t access))
;;

let queue ?location t access query progress =
  t.display <- Some (Searching (query, location));
  t.pending <- Some (query, progress);
  access.changed ();
  pump t access
;;

let open_ t access ?(return_to_composer = false) () =
  Effect.of_thunk (fun () ->
    if available access
    then (
      t.return_to_composer <- return_to_composer;
      if not (is_open t)
      then (
        access.begin_reading_find ();
        t.openings <- t.openings + 1;
        t.display <- Some Prompt;
        access.changed ())))
;;

let close t access =
  Effect.of_thunk (fun () ->
    if is_open t
    then (
      discard t;
      if t.return_to_composer
      then access.focus_composer ()
      else t.focus_return <- t.focus_return + 1;
      access.end_reading_find ();
      access.changed ()))
;;

let current_input = function
  | Searching (query, _) | Matched (query, _) -> Some query.input
  | Prompt -> Some ""
  | Invalid_term { input; _ } -> Some input
  | Retry { input; _ } -> Some input
;;

let input t = Option.value (Option.bind t.display ~f:current_input) ~default:""

let set_query t access input =
  match t.display, access.projection () with
  | Some _, Some projection ->
    t.pending <- None;
    (match Find.Term.create input with
     | Ok term ->
       let query =
         { input
         ; term
         ; basis = C.Projection.history_basis projection
         ; frontier = frontier projection
         }
       in
       access.restore_reading ();
       queue t access query (start ())
     | Error reason ->
       let display =
         match reason with
         | Empty -> Prompt
         | Too_long -> Invalid_term { input; message = "Enter up to 256 bytes." }
         | Invalid_text -> Invalid_term { input; message = "Enter valid text to find." }
       in
       t.display <- Some display;
       access.restore_reading ();
       access.changed ())
  | _, _ -> observe t access
;;

let change t access input =
  Effect.of_thunk (fun () ->
    if
      not (Option.exists (Option.bind t.display ~f:current_input) ~f:(String.equal input))
    then set_query t access input)
;;

let next_now t access =
  observe t access;
  match t.display with
  | Some (Retry { input; _ }) -> set_query t access input
  | Some (Matched (query, { progress; location })) ->
    (match progress.remaining, progress.next_page with
     | _ :: _, _ | [], Some _ -> queue ?location t access query progress
     | [], None when progress.examined > 0 ->
       queue ?location t access query (start ?total:progress.total ())
     | [], None -> ())
  | Some (Prompt | Invalid_term _ | Searching _) | None -> ()
;;

let next t access = Effect.of_thunk (fun () -> next_now t access)

let submit t access input =
  Effect.of_thunk (fun () ->
    if Option.exists (Option.bind t.display ~f:current_input) ~f:(String.equal input)
    then next_now t access
    else set_query t access input)
;;

type status =
  | Empty
  | Invalid of string
  | Finding
  | Results of
      { count : int
      ; partial : bool
      ; omitted : bool
      ; can_advance : bool
      }
  | Stale
  | Unavailable

let status t =
  match t.display with
  | None | Some Prompt -> Empty
  | Some (Invalid_term { message; _ }) -> Invalid message
  | Some (Searching _) -> Finding
  | Some (Retry { history_changed = true; _ }) -> Stale
  | Some (Retry { history_changed = false; _ }) -> Unavailable
  | Some (Matched (_, { progress; _ })) ->
    Results
      { count = Option.value progress.total ~default:progress.examined
      ; partial = Option.is_none progress.total
      ; omitted = progress.omitted
      ; can_advance = Option.is_some progress.next_page || progress.examined > 0
      }
;;

let location t access =
  let open Option.Let_syntax in
  let%bind projection = access.projection () in
  match t.display with
  | Some
      (Matched (query, { location = Some location; _ }) | Searching (query, Some location))
    when query_matches projection query ->
    (match C.Session_handle.history_page_status location.page ~projection with
     | Current -> Some location
     | Awaiting_projection | Stale -> None)
  | Some _ | None -> None
;;
