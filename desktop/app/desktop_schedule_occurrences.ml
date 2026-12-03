open! Core
module P = Agent_protocol
module Q = P.Recurrence_query
module Read_id = Unique_id.Int ()

type row =
  | Nominal of Q.Occurrence_id.t
  | Range of
      { first : Q.Occurrence_id.t
      ; last : int64
      }

let equal_row t other =
  match t, other with
  | Nominal first, Nominal second -> Q.Occurrence_id.equal first second
  | Range first, Range second ->
    Q.Occurrence_id.equal first.first second.first && Int64.equal first.last second.last
  | Nominal _, Range _ | Range _, Nominal _ -> false
;;

let range (range : Q.History.range) =
  Range
    { first = { definition = range.definition; slot = range.first_slot }
    ; last = range.last_slot
    }
;;

type reading =
  { id : Read_id.t
  ; attempt : int
  }

type evidence =
  | Not_requested
  | Reading_run
  | Run_unavailable
  | Run_receipt of P.Run_query.View.t

type inspection =
  | Idle
  | Reading of reading
  | Observed of int * P.Run_query.View.t option

type t =
  { mutable selected : row option
  ; mutable inspection : inspection
  }

let create () = { selected = None; inspection = Idle }

let clear t =
  t.selected <- None;
  t.inspection <- Idle
;;

let expanded t row = Option.exists t.selected ~f:(equal_row row)

let toggle t row =
  t.selected <- Option.some_if (not (expanded t row)) row;
  t.inspection <- Idle
;;

let run_evidence t id ~attempt =
  if not (expanded t (Nominal id))
  then Not_requested
  else (
    match t.inspection with
    | Reading reading when Int.equal reading.attempt attempt -> Reading_run
    | Observed (current, Some view) when Int.equal current attempt -> Run_receipt view
    | Observed (current, None) when Int.equal current attempt -> Run_unavailable
    | Idle | Reading _ | Observed _ -> Not_requested)
;;

let begin_read t id ~attempt =
  if not (expanded t (Nominal id))
  then None
  else (
    match run_evidence t id ~attempt with
    | Reading_run -> None
    | Run_receipt _ | Run_unavailable ->
      t.inspection <- Idle;
      None
    | Not_requested ->
      let reading = { id = Read_id.create (); attempt } in
      t.inspection <- Reading reading;
      Some reading)
;;

let is_reading t reading =
  match t.inspection with
  | Reading current -> Read_id.equal current.id reading.id
  | Idle | Observed _ -> false
;;

let finish_read t reading result =
  if is_reading t reading
  then t.inspection <- Observed (reading.attempt, Result.ok result |> Option.join)
;;

let rows (status : Q.Status.t) (history : Q.History.t) =
  let retained =
    List.map history.occurrences ~f:(fun (row : Q.Occurrence.t) ->
      row.nominal, row.attempts)
  in
  let missing (nominal : Q.Nominal.t) =
    not
      (List.exists retained ~f:(fun ((other : Q.Nominal.t), _) ->
         Q.Occurrence_id.equal nominal.occurrence other.occurrence))
  in
  retained
  @ List.filter_map status.ready ~f:(fun nominal ->
    Option.some_if (missing nominal) (nominal, []))
;;

let contains status (history : Q.History.t) = function
  | Nominal id ->
    List.exists (rows status history) ~f:(fun ((nominal : Q.Nominal.t), _) ->
      Q.Occurrence_id.equal id nominal.occurrence)
  | Range _ as selected ->
    List.exists history.retained_ranges ~f:(fun item -> equal_row selected (range item))
;;
