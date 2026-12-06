open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Runtime = Library_manage_runtime
module Form = Library_organizer
module Browser = Library_browser
module M = Library_mutations
module Theme = Desktop_theme
module Input = Gpuio_eio.Text_input
module Cont = Bonsai.Cont

let key = Key.of_string_exn
let px = Length.px_exn
let style = Style.create_exn

open Library_organizer_content

let remove_session organizer library window form review ~appearance ~layout ~resources =
  let row = Runtime.removal_row review in
  let compact = Workbench.Layout.compact layout in
  let busy = Form.working form in
  let pending = Form.pending form in
  let can_confirm = Form.can_confirm_removal form review in
  let name = session_name row in
  let server =
    Runtime.removal_expected review
    |> P.Session_lifecycle.Expected.reference
    |> P.Session_ref.server_id
  in
  let host, local =
    match Browser.host library with
    | Some (host, local, current) when P.Id.Server.equal server current -> host, local
    | _ -> P.Id.Server.to_string server, false
  in
  let identity =
    let text tone value =
      View.text
        ~style:
          (style
             (Theme.text_style ~size:12. ~weight:500 ~tone
              @ [ Min_width (px 0.); White_space Normal ]))
        value
    in
    let host =
      View.row
        ~style:(style [ Align_items Center; Gap (px 4.); Min_width (px 0.) ])
        [ Resources.icon
            resources
            (if local then Laptop else Server)
            ~size:13.
            ~color:(Color.rgb_exn 0xf29ba3)
            ()
        ; text Secondary host
        ]
    in
    let items = [ text Primary name; host ] in
    if compact
    then View.column ~style:(style [ Align_items Start; Gap (px 4.) ]) items
    else View.row ~style:(style [ Align_items Center; Gap (px 7.); Wrap Wrap ]) items
  in
  let export =
    Option.some_if
      ((not pending) && Form.allows form View_session_transcript)
      (Library_manage_card.button
         ~appearance
         resources
         ~compact
         ~enabled:(not busy)
         ~token:Download
         ~label:"Export transcript"
         ~on_press:(fun () -> Form.export organizer form ~window))
  in
  let status =
    match Form.error form with
    | Some error -> [ note ~tone:Attention error.P.Error.message ]
    | None when (not can_confirm) && not busy ->
      [ note
          ~tone:Attention
          "Session state or access changed. Refresh before trying again."
      ]
    | None when Form.exported form -> [ note ~tone:Secondary "Transcript exported." ]
    | None -> []
  in
  let title = "Delete session?" in
  let width = Workbench.Layout.width layout in
  Confirmation_sheet.create_with_content
    ~library_appearance:appearance
    ~key:(key ("remove-session-" ^ Form.Form_id.to_string (Form.id form)))
    ~title
    ~appearance:(Permanent_removal resources)
    ~leading:
      (Library_style.emblem
         resources
         Trash
         ~size:(if compact then 38. else 43.)
         ~glyph_size:22.
         ~tone:0xf29ba3)
    ~identity
    ~close:(resources, "Close session settings")
    ?body_max_height:
      (Option.some_if
         Float.(width <= 360.)
         (Float.max 70. ((Workbench.Layout.height layout *. 0.84) -. 208.)))
    ~width:(Float.min 514. (width -. 32.))
    ~content:
      (View.column
         ~style:(style [ Gap (px 8.); Min_width (px 0.) ])
         (note
            ~tone:Secondary
            "Permanently delete this stopped session and its saved transcript."
          :: status))
    ?secondary_action:export
    ~focus_cancel:true
    ~cancel:(fun () -> Form.dismiss organizer)
    ~confirm_label:(if pending then "Check original receipt" else "Delete session")
    ~confirm:(fun () -> Form.submit organizer form ~name:"" ~tags:"")
    ~confirm_enabled:((not busy) && can_confirm)
    ~destructive:(not pending)
    ~compact
    ()
;;

let render_form organizer library form ~appearance ~layout ~resources ~name ~tags:_ =
  let busy = Form.working form in
  let pending = Form.pending form in
  let compact = Workbench.Layout.compact layout in
  let from input default =
    Option.value_map (Input.snapshot input) ~default ~f:Text_input.Snapshot.text
  in
  let submit () =
    Form.submit organizer form ~name:(from name (Form.initial_name form)) ~tags:""
  in
  let field title input text =
    label title (Input.view input ~style:(input_style appearance) ~initial_text:text)
  in
  let name_field title = field title name (Form.initial_name form) in
  let title, confirm_label, destructive, content, confirm =
    match Form.page form with
    | Manage _ | Confirm_remove _ -> assert false
    | Organize (kind, selected) ->
      let destination =
        match selected with
        | None -> Form.dismiss organizer
        | Some (M.Project_row row) ->
          Bonsai.Effect.Many
            [ Form.view_group
                organizer
                form
                (Project row.id)
                ~title:(P.Organization_group.Name.to_string row.name)
            ; Form.dismiss organizer
            ]
        | Some (Collection_row row) ->
          Bonsai.Effect.Many
            [ Form.view_group
                organizer
                form
                (Collection row.id)
                ~title:(P.Organization_group.Name.to_string row.name)
            ; Form.dismiss organizer
            ]
      in
      ( "Organize sessions"
      , (if Option.is_some selected then "View in library" else "Done")
      , false
      , organizer_body
          organizer
          library
          form
          ~appearance
          ~resources
          ~kind
          ~selected
          ~compact
      , fun () -> destination )
    | Create_group kind ->
      let description = group_kind kind in
      "New " ^ description, "Create " ^ description, false, [ name_field "Name" ], submit
    | Rename_group row ->
      let kind, _ = group row in
      "Rename " ^ kind, "Save name", false, [ name_field "Name" ], submit
    | Verify_delete row ->
      let kind, name = group row in
      ( "Delete " ^ kind
      , "Delete " ^ kind
      , true
      , [ note
            ~tone:Secondary
            (name ^ " will be removed. Its sessions remain in the library.")
        ]
      , submit )
    | Confirm_archive row ->
      ( "Archive session"
      , "Archive session"
      , true
      , [ note
            ~tone:Secondary
            (session_name row
             ^ " will leave the active library. Restore it from Archived.")
        ]
      , submit )
    | Confirm_restore row ->
      ( "Restore session"
      , "Restore session"
      , false
      , [ note
            ~tone:Secondary
            (session_name row
             ^ " will return to the library. Resume eligibility is a separate action.")
        ]
      , submit )
    | Confirm_resume row ->
      ( "Resume eligibility"
      , "Allow resume"
      , false
      , [ note
            ~tone:Secondary
            (session_name row
             ^ " will be available to open. Starting the session is a separate action.")
        ]
      , submit )
  in
  let notice =
    List.map
      (Option.to_list (Form.error form))
      ~f:(fun error -> note ~tone:Attention error.P.Error.message)
  in
  let leading =
    match Form.page form with
    | Organize (kind, selected) ->
      let tone =
        match selected with
        | Some (M.Collection_row row) -> Library_style.tone (Collection row.id)
        | _ -> 0xc5b0f5
      in
      let icon =
        match kind with
        | M.Project -> Resources.Icon.Workspace
        | Collection -> Inspector_layers
      in
      Some (Library_style.emblem resources icon ~size:42. ~glyph_size:22. ~tone)
    | _ -> None
  in
  let subtitle =
    match Form.page form with
    | Organize (Project, _) -> Some "Keep related sessions together."
    | Organize (Collection, _) -> Some "Bring sessions together across projects."
    | _ -> None
  in
  let close =
    match Form.page form with
    | Organize _ -> Some (resources, "Close Organizer")
    | _ -> None
  in
  let body_max_height =
    let narrow = Float.(Workbench.Layout.width layout <= 360.) in
    let fixed_actions =
      match Form.page form with
      | Organize _ | Manage _ -> true
      | Confirm_archive _ | Confirm_restore _ | Confirm_resume _ | Verify_delete _ ->
        narrow
      | _ -> false
    in
    Option.some_if
      fixed_actions
      (let height = Workbench.Layout.height layout in
       (* Reserve space for a wrapping heading and fixed, independently clickable actions. *)
       let chrome = if narrow then 220. else 166. in
       Float.max 80. ((height *. 0.84) -. chrome))
  in
  Confirmation_sheet.create_with_content
    ~library_appearance:appearance
    ~key:(key ("organize-" ^ Form.Form_id.to_string (Form.id form)))
    ~title
    ?leading
    ?subtitle
    ?close
    ?body_max_height
    ~standard:(not destructive)
    ~width:
      (match Form.page form with
       | Organize _ -> 748.
       | _ -> 490.)
    ~content:
      (View.column ~style:(style [ Gap (px 10.); Min_width (px 0.) ]) (content @ notice))
    ~cancel:(fun () -> Form.dismiss organizer)
    ~confirm_label:(if pending then "Check original receipt" else confirm_label)
    ~confirm
    ~confirm_enabled:(not busy)
    ~destructive
    ~compact
    ()
;;

let field window label ~editable graph =
  let config =
    let open Cont.Let_syntax in
    let%arr label = label
    and editable = editable in
    Text_input.Config.create ~mode:Single_line ~label ~read_only:(not editable) ()
    |> Or_error.ok_exn
  in
  Input.create window ~config graph
;;

let component organizer ~library ~appearance ~window ~changes graph =
  let open Cont.Let_syntax in
  let module Key = struct
    module T = struct
      type t = Form.Form_id.t * int [@@deriving compare, sexp_of]
    end

    include T
    include Comparator.Make (T)
  end
  in
  let forms =
    let%arr _revision = changes in
    match Form.presentation organizer with
    | None -> Map.empty (module Key)
    | Some form -> Map.singleton (module Key) (Form.id form, Form.edit_epoch form) form
  in
  let exact =
    Cont.assoc
      (module Key)
      forms
      ~f:(fun _ form graph ->
        let name_label =
          Cont.map form ~f:(fun form ->
            match Form.page form with
            | Manage _ -> "Session name"
            | _ -> "Name")
        in
        let editable =
          let%arr form = form
          and _revision = changes in
          Option.value_map (Form.runtime form) ~default:true ~f:(fun runtime ->
            (Library_manage_runtime.presentation runtime).editable)
        in
        let name = field window name_label ~editable graph in
        let tags = field window (Cont.return "Tags") ~editable graph in
        let%arr name = name
        and tags = tags
        and form = form
        and _revision = changes
        and appearance = appearance in
        fun layout resources ->
          match Form.page form, Form.runtime form with
          | Confirm_remove review, _ ->
            remove_session
              organizer
              library
              window
              form
              review
              ~appearance
              ~layout
              ~resources
          | _, Some runtime ->
            Library_manage_view.view
              organizer
              form
              runtime
              ~appearance
              ~library
              ~window
              ~layout
              ~resources
              ~name
              ~tags
          | _, None ->
            render_form organizer library form ~appearance ~layout ~resources ~name ~tags)
      graph
  in
  let%arr views = exact in
  fun layout resources ->
    Map.min_elt views |> Option.map ~f:(fun (_, show) -> show layout resources)
;;
