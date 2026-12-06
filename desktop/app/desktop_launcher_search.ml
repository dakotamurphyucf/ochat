open! Core
open Ochat_desktop_ui
open Gpuio
module Snapshot = Command_palette.Snapshot
module Scope = Gpuio_eio.Scope
module Authority = Library_service.Scope
module Results = Launcher_search_results
module Origin = Desktop_launcher_origin
module Search = Library_aggregate.Search
module P = Agent_protocol
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

type request =
  { serial : int
  ; activation : int
  ; route : Workbench.Route.t
  ; snapshot : Snapshot.t
  ; catalog : Desktop_launcher_origin.t
  ; term : P.Search_term.t
  }

type item =
  | Single of Results.item * Library_hosts.selection
  | All_hosts of Search.item

type page =
  | Single_page of Library_hosts.selection * (Results.t, P.Error.t) result
  | All_hosts_page of Search.page

let readable = function
  | Single (item, _) -> Results.can_open item
  | All_hosts item -> Search.is_readable item
;;

let admit item ~still_selected =
  match item with
  | Single (item, _) -> Results.admit item ~still_current:still_selected
  | All_hosts item -> Search.admit item ~still_selected
;;

let line ~size ~weight ~tone value =
  let properties = Desktop_theme.text_style ~size ~weight ~tone in
  View.text
    ~style:
      (Style.create_exn
         (properties
          @ [ Min_width (Length.px_exn 0.); White_space No_wrap; Text_overflow Ellipsis ]
         ))
    value
;;

let shorten_label text ~max_bytes =
  if String.length text <= max_bytes
  then text
  else (
    let ellipsis = "…" in
    (* The result and workspace names are validated UTF-8 before presentation. *)
    let rec boundary index =
      if Char.to_int text.[index] land 0xc0 = 0x80 then boundary (index - 1) else index
    in
    String.prefix text (boundary (max_bytes - String.length ellipsis)) ^ ellipsis)
;;

let scoped_label ~prefix ~title ~host ~workspace =
  let source =
    Option.value_map workspace ~default:host ~f:(fun workspace ->
      shorten_label workspace ~max_bytes:1024 ^ " · " ^ host)
  in
  (* Command labels allow 4096 bytes. Keep the complete verified host name
     so long, colliding session titles remain distinguishable across hosts. *)
  let suffix = " · " ^ source in
  let title =
    shorten_label title ~max_bytes:(4096 - String.length prefix - String.length suffix)
  in
  prefix ^ title ^ suffix
;;

let row ~resources request index ~enabled ~label ~title ~detail ~icon ~invoke =
  let px = Length.px_exn in
  let style = Style.create_exn in
  let content =
    View.row
      ~style:
        (style
           [ Align_items Center
           ; Gap (px 13.)
           ; Width (Length.percent_exn 100.)
           ; Min_width (px 0.)
           ])
      ([ Resources.icon resources icon ~size:15. ~color:(Desktop_theme.color Accent) ()
       ; View.column
           ~style:(style [ Grow 1.; Gap (px 2.); Min_width (px 0.); Overflow_x Hidden ])
           [ line ~size:14. ~weight:630 ~tone:Primary title
           ; line ~size:11.5 ~weight:450 ~tone:Muted detail
           ]
       ]
       @ if enabled then [ Desktop_theme.text ~size:11. ~tone:Secondary "↵" ] else [])
  in
  { Workbench.id =
      Command.Id.of_string (sprintf "ochat.search.%d.%d" request.serial index)
      |> Or_error.ok_exn
  ; label
  ; keywords = []
  ; content
  ; enabled
  ; invoke
  }
;;

let component ~window ~clock ~changes ~capture ~open_admitted graph =
  let tasks = Gpuio_eio.App.Window.scope window in
  let serial = ref 0 in
  let activation = ref 0 in
  let running = ref None in
  let results = Cont.Expert.Var.create None in
  let retire () =
    incr serial;
    Option.iter !running ~f:Scope.Task.cancel;
    running := None;
    Cont.Expert.Var.set results None
  in
  let current request =
    Int.equal request.serial !serial && Origin.current request.catalog.catalog
  in
  let search route snapshot =
    let open Option.Let_syntax in
    let%bind snapshot = Option.filter snapshot ~f:(fun s -> not (Snapshot.composing s)) in
    let%bind term =
      P.Search_term.create (String.strip (Snapshot.query snapshot)) |> Result.ok
    in
    let%map catalog = capture route in
    let request =
      { serial = !serial; activation = !activation; route; snapshot; catalog; term }
    in
    let f () =
      Eio.Time.sleep clock 0.10;
      let apply page =
        if current request then Cont.Expert.Var.set results (Some (request, page))
      in
      match catalog.catalog with
      | Single { authority; query; selection } ->
        let page = Results.read authority query ~term in
        ignore
          (Authority.publish authority (fun () -> apply (Single_page (selection, page))))
      | All_hosts scope -> apply (All_hosts_page (Search.read (Search.first scope ~term)))
    in
    running := Scope.start tasks ~f ~on_result:(fun _ -> Effect.Ignore) |> Result.ok
  in
  let observe route snapshot =
    Effect.of_thunk (fun () ->
      if Option.is_some snapshot then incr activation;
      retire ();
      ignore (search route snapshot : unit option))
  in
  Cont.Edge.lifecycle ~on_deactivate:(Cont.return (Effect.of_thunk retire)) graph;
  let open Cont.Let_syntax in
  let%arr page = Cont.Expert.Var.value results
  and _state = changes in
  let rows ~resources (context : Workbench.context) snapshot =
    match page with
    | Some (request, page)
      when current request
           && Workbench.Route.equal request.route context.route
           && Snapshot.same_query request.snapshot snapshot ->
      (* A selected native command dismisses the picker. Once invoked its
         original route and catalog own admission, independently of popup state. *)
      let still_selected () =
        Int.equal request.activation !activation && Origin.current request.catalog.catalog
      in
      let more () =
        if still_selected ()
        then request.catalog.more request.term ~still_selected context
        else Effect.Ignore
      in
      let open_item item () =
        let still_selected () = still_selected () && readable item in
        if not (still_selected ())
        then Effect.Ignore
        else
          Effect.of_thunk (fun () ->
            let failed _ = more () in
            let on_result = function
              | Ok (Ok (admission, anchor)) when still_selected () ->
                open_admitted
                  admission
                  anchor
                  ~still_selected
                  ~failed
                  ~navigate:context.navigate
              | _ when still_selected () -> more ()
              | _ -> Effect.Ignore
            in
            match
              Scope.start tasks ~f:(fun () -> admit item ~still_selected) ~on_result
            with
            | Ok _ -> ()
            | Error _ -> ())
      in
      let items, broader =
        match page with
        | Single_page (selection, Ok page) ->
          ( List.filter_map page.Results.items ~f:(fun item ->
              Option.some_if (Results.can_open item) (Single (item, selection)))
          , Option.some_if page.more "See all results in Library" )
        | Single_page (_, Error { code = Permission_denied | Unauthenticated; _ }) ->
          [], None
        | Single_page (_, Error _) -> [], Some "Retry search in Library"
        | All_hosts_page page ->
          let page = Search.current page in
          ( List.map page.items ~f:(fun item -> All_hosts item)
          , Option.some_if
              (Option.is_some page.next || not (List.is_empty page.unavailable))
              "See results and runtime status in Library" )
      in
      List.mapi items ~f:(fun index item ->
        let result, host =
          match item with
          | Single (item, selection) -> item, Library_hosts.display_name selection
          | All_hosts item -> Search.result item, Search.origin item
        in
        let title = Results.title result in
        let excerpt = Results.excerpt result in
        let workspace =
          Results.workspace_name result ~embedded:request.catalog.embedded_workspace
        in
        let detail =
          match item, excerpt with
          | _, None ->
            Option.value_map workspace ~default:host ~f:(fun workspace ->
              workspace ^ " · " ^ host)
          | Single _, Some excerpt -> excerpt
          | All_hosts _, Some excerpt -> host ^ " · " ^ excerpt
        in
        let prefix =
          if Option.is_some excerpt then "Open message in " else "Open session "
        in
        (* The native palette paints custom row content separately from its
           accessibility name. Include the authorized scope in that name. *)
        let label = scoped_label ~prefix ~title ~host ~workspace in
        row
          ~resources
          request
          index
          ~enabled:true
          ~label
          ~title
          ~detail
          ~icon:(if Option.is_some excerpt then Messages else Sessions)
          ~invoke:(open_item item))
      @ List.map (Option.to_list broader) ~f:(fun title ->
        row
          ~resources
          request
          (List.length items)
          ~enabled:true
          ~label:title
          ~title
          ~detail:(P.Search_term.text request.term)
          ~icon:Search
          ~invoke:more)
    | _ -> []
  in
  { Workbench.observe; rows }
;;
