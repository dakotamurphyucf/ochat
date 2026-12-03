open! Core
module P = Agent_protocol
module A = P.Authoring
module Client = Agent_client.Authoring
module Expected = A.Context.Expected
module Bytes = Chatml_source
module Locations = Analysis_locations
module Lexical = A.Assistance.Lexical
module Analyze = A.Analysis.Analyze

module Draft = struct
  type t =
    { base : A.Source.t
    ; editor : A.Source.t
    ; contents : string
    ; editor_revision : int
    }

  let create ~base ~editor ~contents ~editor_revision =
    { base; editor; contents; editor_revision }
  ;;
end

type input =
  | Semantic of A.Analysis.Target.selector
  | Lexical of Lexical.View.t

type diagnostic =
  { value : A.Analysis.Diagnostic.t
  ; primary : Locations.site option
  ; related : (A.Analysis.Diagnostic.Related.t * Locations.site) list
  }

type evidence =
  | Checked of Analyze.t * diagnostic list
  | Scanned of Lexical.Result.t

type t =
  { context : Expected.t
  ; source : A.Source.t
  ; evidence : evidence
  ; editors : (A.Source.t * A.Source.t) list
  }

let failure code message = Error (P.Error.create code ~message ~retryable:false ())

let check current =
  if current () then Ok () else failure Interrupted "The analysis input changed."
;;

let bound (drafts : Draft.t list) =
  if
    List.length drafts <= 6
    && List.sum (module Int) drafts ~f:(fun draft -> String.length draft.contents)
       <= 1024 * 1024
    && not
         (List.contains_dup drafts ~compare:(fun a b ->
            Bytes.Id.compare (A.Source.id a.base) (A.Source.id b.base)))
  then Ok ()
  else failure Resource_limit "The open drafts exceed the Studio analysis limit."
;;

let replace client ~current ~context (draft : Draft.t) =
  let open Result.Let_syntax in
  let%bind () = check current in
  let checkpoint = Eio.Fiber.check in
  let digest = Bytes.Digest.of_contents draft.contents ~checkpoint in
  if
    Bytes.Digest.equal digest (A.Source.digest draft.base)
    && Int.equal (String.length draft.contents) (A.Source.byte_length draft.base)
  then Ok draft.base
  else (
    let%bind request =
      A.Document.Version_request.create
        ~context:(Expected.of_view !context)
        ~source_id:(A.Source.id draft.base)
    in
    let%bind expected = Client.document_version client request in
    let%bind () = check current in
    if not (A.Source.equal draft.base (A.Document.Version.source expected))
    then failure Conflict "The captured source changed before analysis."
    else (
      let%bind request =
        A.Document.Replace_request.create
          ~expected
          ~next_editor_revision:draft.editor_revision
          ~contents:draft.contents
      in
      let%bind receipt = Client.replace_document client request in
      context := receipt.context;
      let confirmed = A.Document.Version.source receipt.version in
      if Bytes.Digest.equal digest (A.Source.digest confirmed)
      then Ok confirmed
      else failure Conflict "The host acknowledged different draft bytes."))
;;

let semantic client ~current ~context ~drafts target =
  let open Result.Let_syntax in
  let%bind request = Analyze.Request.create ~context ~target in
  let%map result = Client.analyze client request in
  let diagnostics =
    match result with
    | Analyze.Complete { diagnostics; _ } | Failed { diagnostics; _ } -> diagnostics
    | Unavailable _ -> []
  in
  let indexes =
    List.map drafts ~f:(fun (source, contents) ->
      source, lazy (Locations.create source ~contents))
  in
  let authored source =
    List.find indexes ~f:(fun (known, _) -> A.Source.equal source known)
    |> Option.bind ~f:(fun (_, index) -> Lazy.force index)
  in
  let external_reads = ref [] in
  let remaining_reads = ref 2 in
  let inventory =
    lazy
      (let%bind request =
         A.Source_read.List_request.create
           ~context
           ~package_namespace:None
           ~directory:None
       in
       let%bind response = Client.list_sources client request in
       if A.Source_read.List_result.truncated response
       then failure Resource_limit "The external source inventory is incomplete."
       else Ok (A.Source_read.List_result.sources response))
  in
  let external_read ~member ~digest =
    match
      List.find !external_reads ~f:(fun (name, known, _) ->
        String.equal name member && Bytes.Digest.equal digest known)
    with
    | Some (_, _, index) -> index
    | None when !remaining_reads > 0 && current () ->
      Int.decr remaining_reads;
      let read =
        let open Option.Let_syntax in
        let%bind sources = Lazy.force inventory |> Result.ok in
        let candidates =
          List.filter sources ~f:(fun source ->
            String.equal member (Bytes.Id.relative_path (A.Source.id source))
            && Bytes.Digest.equal digest (A.Source.digest source))
        in
        match candidates with
        | [ source ] when current () && A.Source.byte_length source <= 256 * 1024 ->
          let%bind request =
            A.Source_read.Read_request.create ~context ~source_id:(A.Source.id source)
            |> Result.ok
          in
          let%bind receipt = Client.read_source client request |> Result.ok in
          Locations.create source ~contents:(A.Source_read.Read_result.contents receipt)
        | _ -> None
      in
      external_reads := (member, digest, read) :: !external_reads;
      read
    | None -> None
  in
  let project site = Locations.project site ~authored ~external_read in
  let diagnostics =
    List.map diagnostics ~f:(fun value ->
      let module Diagnostic = A.Analysis.Diagnostic in
      let primary = Option.map (Diagnostic.site value) ~f:project in
      let related =
        List.map (Diagnostic.related value) ~f:(fun related ->
          related, project (Diagnostic.Related.site related))
      in
      { value; primary; related })
  in
  Checked (result, diagnostics)
;;

let run client ~current ~open_context ~drafts ~input =
  let open Result.Let_syntax in
  let%bind () = check current in
  let%bind initial, basis = open_context () in
  let context = ref initial in
  Exn.protect
    ~finally:(fun () ->
      Eio.Cancel.protect (fun () ->
        let expected = Expected.of_view !context in
        ignore
          (Client.close_context client (A.Context.Close_request.create ~expected)
           : (_, _) result)))
    ~f:(fun () ->
      let%bind () = check current in
      let%bind active, rest = drafts initial basis in
      let drafts = active :: rest in
      let%bind () = bound drafts in
      let%bind source = replace client ~current ~context active in
      let%bind rest =
        List.fold_result rest ~init:[] ~f:(fun captured (draft : Draft.t) ->
          let%map source = replace client ~current ~context draft in
          (source, draft) :: captured)
      in
      let sources = (source, active) :: rest in
      let context = Expected.of_view !context in
      let%bind () = check current in
      let%bind evidence =
        match input with
        | Semantic target ->
          let drafts =
            List.map sources ~f:(fun (source, (draft : Draft.t)) ->
              source, draft.contents)
          in
          semantic client ~current ~context ~drafts target
        | Lexical view ->
          let%bind request = Lexical.Request.create ~context ~source ~view in
          let%map result = Client.lexical client request in
          Scanned result
      in
      if Client.is_current_context client context && current ()
      then (
        let editors =
          List.map sources ~f:(fun (source, (draft : Draft.t)) -> draft.editor, source)
        in
        Ok { context; source; evidence; editors })
      else failure Interrupted "The analysis context changed.")
;;
