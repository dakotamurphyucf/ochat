open! Core
module Native = Gpuio.Text_input
module Input = Gpuio_eio.Text_input

type t =
  { snapshot : Native.Snapshot.t
  ; path : string list
  ; prefix : string
  ; start_byte : int
  ; stop_byte : int
  }

let path t = t.path
let prefix t = t.prefix
let is_word char = Char.is_alphanum char || Char.equal char '_' || Char.equal char '\''
let is_qualified char = is_word char || Char.equal char '.'

let site snapshot =
  let selection = Native.Snapshot.selection snapshot in
  let cursor = Native.Selection.head selection in
  if
    (not (Int.equal (Native.Selection.anchor selection) cursor))
    || Option.is_some (Native.Snapshot.composition snapshot)
  then None
  else (
    let source = Native.Snapshot.text snapshot in
    let rec before byte =
      if byte > 0 && is_qualified source.[byte - 1] then before (byte - 1) else byte
    in
    let rec after byte =
      if byte < String.length source && is_word source.[byte]
      then after (byte + 1)
      else byte
    in
    let start = before cursor in
    match
      String.sub source ~pos:start ~len:(cursor - start)
      |> String.split ~on:'.'
      |> List.rev
    with
    | [] -> None
    | [ "" ] -> None
    | prefix :: path ->
      Some
        { snapshot
        ; prefix
        ; path = List.rev path
        ; start_byte = cursor - String.length prefix
        ; stop_byte = after cursor
        })
;;

let unchanged t current =
  Native.Revision.equal
    (Native.Snapshot.revision current)
    (Native.Snapshot.revision t.snapshot)
  && Native.Selection.equal
       (Native.Snapshot.selection current)
       (Native.Snapshot.selection t.snapshot)
  && String.equal (Native.Snapshot.text current) (Native.Snapshot.text t.snapshot)
  && Option.is_none (Native.Snapshot.composition current)
;;

let apply t ~input ~name =
  let open Bonsai.Effect.Let_syntax in
  let%bind current = Input.read_snapshot input in
  match current with
  | Error _ as failure -> Bonsai.Effect.return failure
  | Ok current when not (unchanged t current) ->
    Bonsai.Effect.return (Error Native.Command_error.Stale_revision)
  | Ok _ ->
    let previous = Native.Snapshot.text t.snapshot in
    let text =
      String.prefix previous t.start_byte ^ name ^ String.drop_prefix previous t.stop_byte
    in
    let cursor = t.start_byte + String.length name in
    let selection =
      Native.Selection.create ~anchor:cursor ~head:cursor |> Or_error.ok_exn
    in
    Input.replace_if_unchanged
      input
      t.snapshot
      ~selection:(Select selection)
      ~undo:Record
      text
;;
