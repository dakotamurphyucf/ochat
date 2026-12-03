open! Core
module Commands = Agent_client.Session_commands

type mode =
  | Automatic
  | Browse
  | Dismissed of string

type direction =
  | Previous
  | Next

type menu =
  { rows : Commands.Row.t list
  ; selected : Commands.Id.t option
  ; error : string option
  ; scroll_serial : int64
  }

type t =
  { notify : unit -> unit
  ; mutable mode : mode
  ; mutable selection : Commands.Id.t option
  ; mutable error : string option
  ; mutable text : string
  ; mutable scroll_serial : int64
  }

let create ~changed =
  { notify = changed
  ; mode = Automatic
  ; selection = None
  ; error = None
  ; text = ""
  ; scroll_serial = 0L
  }
;;

let is_command_line text =
  String.is_prefix text ~prefix:"/"
  && (not
        (String.exists text ~f:(function
           | '\n' | '\r' -> true
           | _ -> false)))
  && Option.value_map
       (String.lsplit2 (String.drop_prefix text 1) ~on:'/')
       ~default:true
       ~f:(fun (before_slash, _) ->
         String.exists before_slash ~f:(function
           | ' ' | '\t' -> true
           | _ -> false))
;;

let show t =
  t.mode <- Browse;
  t.scroll_serial <- Int64.succ t.scroll_serial;
  t.selection <- None;
  t.error <- None;
  t.notify ()
;;

let dismiss t ~text =
  t.mode <- Dismissed text;
  t.selection <- None;
  t.error <- None;
  t.notify ()
;;

let changed t ~text =
  if not (String.equal text t.text)
  then (
    t.text <- text;
    t.scroll_serial <- Int64.succ t.scroll_serial;
    t.mode <- Automatic;
    t.selection <- None;
    t.error <- None)
;;

let reject t message =
  t.error <- Some message;
  t.notify ()
;;

let id (row : Commands.Row.t) = row.metadata.id

let menu t context ~text =
  match t.mode with
  | Dismissed prior when String.equal prior text -> None
  | Automatic | Browse | Dismissed _ ->
    let open Option.Let_syntax in
    let%map rows =
      if is_command_line text
      then Some (Commands.complete context ~surface:Composer ~query:text)
      else (
        match t.mode with
        | Browse -> Some (Commands.help context ~surface:Composer)
        | Automatic | Dismissed _ -> None)
    in
    let selected =
      match t.selection with
      | Some selected
        when List.exists rows ~f:(fun row -> Commands.Id.equal (id row) selected) ->
        Some selected
      | _ -> Option.map (List.hd rows) ~f:id
    in
    { rows; selected; error = t.error; scroll_serial = t.scroll_serial }
;;

let move t menu direction =
  match menu.rows with
  | [] -> ()
  | rows ->
    let selected =
      List.findi rows ~f:(fun _ row ->
        Option.exists menu.selected ~f:(Commands.Id.equal (id row)))
    in
    let next =
      match selected, direction with
      | None, _ -> 0
      | Some (index, _), Previous -> (index + List.length rows - 1) % List.length rows
      | Some (index, _), Next -> (index + 1) % List.length rows
    in
    t.selection <- Some (id (List.nth_exn rows next));
    t.scroll_serial <- Int64.succ t.scroll_serial;
    t.error <- None;
    t.notify ()
;;
