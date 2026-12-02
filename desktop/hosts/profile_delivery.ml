open! Core

type t =
  | Retired
  | Current of Runtime_profile.t
  | Replaced of Runtime_profile.t
  | Forgotten

let resolve profiles ~still_current approval =
  if not still_current
  then Retired
  else (
    match
      List.find profiles ~f:(fun row ->
        String.equal (Runtime_profile.name row) (Runtime_profile.name approval))
    with
    | None -> Forgotten
    | Some row ->
      (match Runtime_profile.same_approval row approval with
       | Ok true -> Current row
       | Ok false | Error _ -> Replaced row))
;;

let reconcile store ~env ~allowed ~apply =
  let deliver result = if allowed () then apply result in
  if allowed ()
  then (
    match
      Result.bind store ~f:(fun store ->
        Runtime_profiles.with_snapshot store ~env (fun rows -> deliver (Ok rows)))
    with
    | Ok () -> ()
    | Error error -> deliver (Error error))
;;
