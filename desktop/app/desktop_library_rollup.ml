open! Core
module Aggregate = Library_aggregate
module Search = Aggregate.Search
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect

type view =
  | Catalog
  | Attention
[@@deriving equal]

type page =
  | Sessions of Aggregate.page
  | Matches of Search.page

type cursor =
  | Sessions of Aggregate.cursor
  | Matches of Search.cursor

type history =
  { page : page
  ; before : int
  ; number : int
  }

type snapshot =
  { workspace : Aggregate.workspace
  ; filter : Library_browser.filter
  ; term : Agent_protocol.Search_term.t option
  ; position : int
  }

type browsing =
  { mutable pages : history list
  ; mutable task : Scope.Task.t option
  ; mutable request : unit ref
  ; mutable term : Agent_protocol.Search_term.t option
  ; mutable notice : Agent_protocol.Error.t option
  }

type t =
  { scope : Scope.t
  ; changed : unit -> unit
  ; catalog : browsing
  ; attention : browsing
  ; badge : browsing
  ; mutable sources : Aggregate.source list
  ; mutable workspace : Aggregate.workspace
  ; mutable visible : view option
  ; mutable filter : Library_browser.filter
  ; mutable selection : unit ref
  ; mutable view_scope : unit ref
  }

type presentation =
  { filter : Library_browser.filter
  ; page : Aggregate.presentation option
  ; matches : Search.presentation option
  ; term : string
  ; notice : Agent_protocol.Error.t option
  ; loading : bool
  ; restart : bool
  ; previous : bool
  ; has_next : bool
  ; first_row : int
  }

let browsing () =
  { pages = []; task = None; request = ref (); term = None; notice = None }
;;

let create ~scope ~changed =
  { scope
  ; changed
  ; catalog = browsing ()
  ; attention = browsing ()
  ; badge = browsing ()
  ; sources = []
  ; workspace = Authorized_catalog
  ; visible = None
  ; filter = All
  ; selection = ref ()
  ; view_scope = ref ()
  }
;;

let maximum_previous = 32

let store t = function
  | Catalog -> t.catalog
  | Attention -> t.attention
;;

let selected t view = Option.exists t.visible ~f:(equal_view view)
let workspace t = t.workspace

let scope t view =
  match view with
  | Catalog -> t.workspace, t.filter
  | Attention -> Aggregate.Authorized_catalog, Library_browser.Needs_input
;;

let stop state =
  state.request <- ref ();
  Option.iter state.task ~f:Scope.Task.cancel;
  state.task <- None
;;

let load t state ~f ~apply =
  stop state;
  let request = state.request in
  let on_result result =
    Effect.of_thunk (fun () ->
      if phys_equal request state.request
      then (
        state.task <- None;
        Result.iter result ~f:apply;
        Result.iter_error result ~f:(fun _ ->
          state.notice
          <- Some
               (Agent_protocol.Error.invalid_request
                  "Could not finish reading the catalogs."));
        t.changed ()))
  in
  state.notice <- None;
  state.task <- Scope.start t.scope ~f ~on_result |> Result.ok;
  t.changed ()
;;

let capture t view ~current =
  let workspace, filter = scope t view in
  let owner = t.view_scope in
  Search.capture t.sources ~workspace ~filter ~current:(fun () ->
    phys_equal owner t.view_scope && selected t view && current ())
;;

let read (cursor : cursor) : page =
  match cursor with
  | Sessions cursor -> Sessions (Aggregate.read cursor)
  | Matches cursor -> Matches (Search.read cursor)
;;

let next (page : page) : cursor option =
  match page with
  | Sessions page ->
    Option.map (Aggregate.current page).next ~f:(fun cursor -> Sessions cursor)
  | Matches page ->
    Option.map (Search.current page).next ~f:(fun cursor -> Matches cursor)
;;

let size (page : page) =
  match page with
  | Sessions page -> List.length (Aggregate.current page).rows
  | Matches page -> List.length (Search.current page).items
;;

let first ?(position = 1) ?origin t view =
  let state = store t view in
  let cursor : cursor =
    match state.term with
    | None ->
      let workspace, filter = scope t view in
      Sessions (Aggregate.first t.sources ~workspace ~filter)
    | Some term ->
      let origin =
        Option.value_or_thunk origin ~default:(fun () ->
          capture t view ~current:(fun () -> true))
      in
      Matches (Search.first origin ~term)
  in
  let rec replay cursor remaining number before pages =
    let page = read cursor in
    let pages = { page; before; number } :: pages in
    match next page with
    | Some cursor when remaining > 1 ->
      replay cursor (remaining - 1) (number + 1) (before + size page) pages
    | _ -> pages
  in
  load
    t
    state
    ~f:(fun () -> replay cursor position 1 0 [])
    ~apply:(fun pages -> state.pages <- pages)
;;

let refresh_attention t =
  if Option.is_none t.badge.task && not (List.is_empty t.sources)
  then (
    let cursor =
      Aggregate.first t.sources ~workspace:Authorized_catalog ~filter:Needs_input
    in
    load
      t
      t.badge
      ~f:(fun () -> Aggregate.read cursor)
      ~apply:(fun page ->
        t.badge.pages <- [ { page = Sessions page; before = 0; number = 1 } ]))
;;

let sources t sources =
  if not (List.equal Aggregate.same_source t.sources sources)
  then (
    t.sources <- sources;
    t.selection <- ref ();
    stop t.catalog;
    stop t.attention;
    stop t.badge;
    Option.iter t.visible ~f:(first t);
    refresh_attention t;
    t.changed ())
;;

let select_workspace t workspace =
  if not (Aggregate.equal_workspace t.workspace workspace)
  then (
    t.workspace <- workspace;
    t.selection <- ref ();
    t.view_scope <- ref ();
    t.catalog.pages <- [];
    t.catalog.term <- None;
    t.filter <- All;
    if selected t Catalog then first t Catalog)
;;

let leave t =
  t.selection <- ref ();
  t.view_scope <- ref ();
  Option.iter t.visible ~f:(fun view -> stop (store t view));
  t.visible <- None
;;

let enter t view =
  if not (selected t view)
  then (
    leave t;
    t.visible <- Some view;
    let state = store t view in
    state.pages <- [];
    state.term <- None;
    first t view)
;;

let snapshot t view =
  let state = store t view in
  { workspace = t.workspace
  ; filter = t.filter
  ; term = state.term
  ; position =
      Option.value_map (List.hd state.pages) ~default:1 ~f:(fun page -> page.number)
  }
;;

let restore t view (snapshot : snapshot) =
  leave t;
  t.workspace <- snapshot.workspace;
  t.filter <- snapshot.filter;
  let state = store t view in
  state.pages <- [];
  state.term <- snapshot.term;
  t.visible <- Some view;
  if snapshot.position <= maximum_previous + 1
  then first ~position:snapshot.position t view
  else (
    first t view;
    state.notice
    <- Some
         (Agent_protocol.Error.invalid_request
            "This catalog reopened at the first page. The search and filters were \
             restored.");
    t.changed ())
;;

let filter t filter =
  if selected t Catalog && not (Library_browser.equal_filter t.filter filter)
  then (
    t.filter <- filter;
    t.selection <- ref ();
    t.view_scope <- ref ();
    t.catalog.pages <- [];
    first t Catalog)
;;

let submit ?origin t view raw =
  if selected t view
  then (
    let state = store t view in
    let raw = String.strip raw in
    let term =
      if String.is_empty raw
      then Ok None
      else Result.map (Agent_protocol.Search_term.create raw) ~f:Option.some
    in
    match term with
    | Error error ->
      state.notice <- Some error;
      t.changed ()
    | Ok term ->
      t.selection <- ref ();
      if Option.is_none origin then t.view_scope <- ref ();
      state.pages <- [];
      state.term <- term;
      first ?origin t view)
;;

let move t view direction =
  let state = store t view in
  if selected t view && Option.is_none state.task
  then (
    t.selection <- ref ();
    match (direction : Library_pages.direction), state.pages with
    | (Refresh | First), _ -> first t view
    | Previous, _ :: (_ :: _ as previous) ->
      state.pages <- previous;
      t.changed ()
    | Next, current :: _ ->
      Option.iter (next current.page) ~f:(fun cursor ->
        let before = current.before + size current.page in
        load
          t
          state
          ~f:(fun () -> read cursor)
          ~apply:(fun page ->
            let preserved : page option =
              match current.page, page with
              | Sessions previous, Sessions attempted ->
                Option.map
                  (Aggregate.preserve_on_conflict ~previous ~attempted)
                  ~f:(fun page -> (Sessions page : page))
              | Matches previous, Matches attempted ->
                Option.map
                  (Search.preserve_on_conflict ~previous ~attempted)
                  ~f:(fun page -> (Matches page : page))
              | _ -> None
            in
            state.pages
            <- (match preserved with
                | Some page -> [ { current with page } ]
                | None ->
                  { page; before; number = current.number + 1 }
                  :: List.take state.pages maximum_previous)))
    | Next, _ | Previous, _ -> ())
;;

let presentation t view =
  let state = store t view in
  let current = List.hd state.pages in
  let _, filter = scope t view in
  { filter
  ; page =
      Option.bind current ~f:(fun history ->
        match history.page with
        | Sessions page -> Some (Aggregate.current page)
        | Matches _ -> None)
  ; matches =
      Option.bind current ~f:(fun history ->
        match history.page with
        | Matches page -> Some (Search.current page)
        | Sessions _ -> None)
  ; term = Option.value_map state.term ~default:"" ~f:Agent_protocol.Search_term.text
  ; notice = state.notice
  ; loading = Option.is_some state.task
  ; restart =
      List.length state.pages = 1
      && Option.exists current ~f:(fun page -> page.number > 1)
  ; previous = List.length state.pages > 1
  ; has_next =
      Option.exists current ~f:(fun history -> Option.is_some (next history.page))
  ; first_row = Option.value_map current ~default:1 ~f:(fun history -> history.before + 1)
  }
;;

let badge t =
  match t.badge.pages with
  | { page = Sessions page; _ } :: _ -> Some (Aggregate.current page)
  | _ -> None
;;

let attention t =
  Option.value_map (badge t) ~default:(Aggregate.At_least 0) ~f:(fun page ->
    page.needs_input)
;;

let attention_has_more t =
  Option.exists (badge t) ~f:(fun page -> Option.is_some page.next)
;;

let attention_rows t = Option.value_map (badge t) ~default:[] ~f:(fun page -> page.rows)

let bind_selection t view present =
  let on_page () = selected t view && present (presentation t view) in
  if not (on_page ())
  then None
  else (
    let selection = ref () in
    t.selection <- selection;
    Some (fun () -> phys_equal t.selection selection && on_page ()))
;;

let select t view row =
  bind_selection t view (fun model ->
    Option.exists model.page ~f:(fun page -> List.exists page.rows ~f:(phys_equal row)))
;;

let select_match t view item =
  bind_selection t view (fun model ->
    Option.exists model.matches ~f:(fun page ->
      List.exists page.items ~f:(phys_equal item)))
;;
