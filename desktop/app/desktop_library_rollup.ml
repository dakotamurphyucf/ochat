open! Core
module Aggregate = Library_aggregate
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect

type view =
  | Catalog
  | Attention
[@@deriving equal]

type history =
  { page : Aggregate.page
  ; before : int
  }

type browsing =
  { mutable pages : history list
  ; mutable task : Scope.Task.t option
  ; mutable request : unit ref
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
  ; mutable selected : unit ref
  }

type presentation =
  { filter : Library_browser.filter
  ; page : Aggregate.presentation option
  ; loading : bool
  ; previous : bool
  ; first_row : int
  }

let browsing () = { pages = []; task = None; request = ref () }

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
  ; selected = ref ()
  }
;;

let store t = function
  | Catalog -> t.catalog
  | Attention -> t.attention
;;

let selected t view = Option.exists t.visible ~f:(equal_view view)

let stop state =
  state.request <- ref ();
  Option.iter state.task ~f:Scope.Task.cancel;
  state.task <- None
;;

let load t state cursor ~apply =
  stop state;
  let request = state.request in
  let on_result result =
    Effect.of_thunk (fun () ->
      if phys_equal request state.request
      then (
        state.task <- None;
        Result.iter result ~f:apply;
        t.changed ()))
  in
  state.task
  <- Scope.start t.scope ~f:(fun () -> Aggregate.read cursor) ~on_result |> Result.ok;
  t.changed ()
;;

let initial t = function
  | Catalog -> Aggregate.first t.sources ~workspace:t.workspace ~filter:t.filter
  | Attention ->
    Aggregate.first t.sources ~workspace:Authorized_catalog ~filter:Needs_input
;;

let first t view =
  let state = store t view in
  load t state (initial t view) ~apply:(fun page ->
    state.pages <- [ { page; before = 0 } ])
;;

let refresh_attention t =
  if Option.is_none t.badge.task && not (List.is_empty t.sources)
  then
    load t t.badge (initial t Attention) ~apply:(fun page ->
      t.badge.pages <- [ { page; before = 0 } ])
;;

let sources t sources =
  if not (List.equal Aggregate.same_source t.sources sources)
  then (
    t.sources <- sources;
    t.selected <- ref ();
    stop t.catalog;
    stop t.attention;
    stop t.badge;
    Option.iter t.visible ~f:(first t);
    refresh_attention t;
    t.changed ())
;;

let select_workspace t workspace =
  t.workspace <- workspace;
  t.selected <- ref ();
  t.catalog.pages <- [];
  if selected t Catalog then first t Catalog
;;

let leave t =
  t.selected <- ref ();
  Option.iter t.visible ~f:(fun view -> stop (store t view));
  t.visible <- None
;;

let enter t view =
  if not (selected t view)
  then (
    leave t;
    t.visible <- Some view;
    let state = store t view in
    if List.is_empty state.pages then first t view else t.changed ())
;;

let filter t filter =
  if selected t Catalog && not (Library_browser.equal_filter t.filter filter)
  then (
    t.filter <- filter;
    t.selected <- ref ();
    t.catalog.pages <- [];
    first t Catalog)
;;

let move t view direction =
  let state = store t view in
  if selected t view && Option.is_none state.task
  then (
    t.selected <- ref ();
    match (direction : Library_pages.direction), state.pages with
    | (Refresh | First), _ -> first t view
    | Previous, _ :: (_ :: _ as previous) ->
      state.pages <- previous;
      t.changed ()
    | Next, current :: _ when List.length state.pages < 32 ->
      let current_page = Aggregate.current current.page in
      Option.iter current_page.next ~f:(fun cursor ->
        let before = current.before + List.length current_page.rows in
        load t state cursor ~apply:(fun page ->
          state.pages <- { page; before } :: state.pages))
    | Next, _ | Previous, _ -> ())
;;

let presentation t view =
  let state = store t view in
  let current = List.hd state.pages in
  { filter =
      (match view with
       | Catalog -> t.filter
       | Attention -> Needs_input)
  ; page = Option.map current ~f:(fun history -> Aggregate.current history.page)
  ; loading = Option.is_some state.task
  ; previous = List.length state.pages > 1
  ; first_row = Option.value_map current ~default:1 ~f:(fun history -> history.before + 1)
  }
;;

let attention t =
  match t.badge.pages with
  | [] -> Aggregate.At_least 0
  | { page; _ } :: _ -> (Aggregate.current page).needs_input
;;

let select t view row =
  let on_page () =
    selected t view
    && Option.exists (presentation t view).page ~f:(fun page ->
      List.exists page.rows ~f:(phys_equal row))
  in
  if not (on_page ())
  then None
  else (
    let selection = ref () in
    t.selected <- selection;
    Some (fun () -> phys_equal t.selected selection && on_page ()))
;;
