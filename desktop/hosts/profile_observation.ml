open! Core
module P = Agent_protocol

type update =
  | Current
  | Changed of Runtime_profile.t option
  | Unavailable of P.Error.t
  | Monitoring_failed of P.Error.t

type status =
  | Unchecked
  | Confirmed
  | Withheld of P.Error.code
  | Ended

type t =
  { profile : Runtime_profile.t
  ; still_visible : unit -> bool
  ; notify : update -> unit
  ; mutable status : status
  }

let create ~profile ~still_visible ~notify =
  { profile; still_visible; notify; status = Unchecked }
;;

let visible t =
  match t.status with
  | Ended -> false
  | Unchecked | Confirmed | Withheld _ -> t.still_visible ()
;;

let publish t status update =
  t.status <- status;
  t.notify update
;;

let checked t profiles =
  if visible t
  then (
    match profiles with
    | Error error ->
      (match t.status with
       | Withheld code when P.Error.equal_code code error.P.Error.code -> ()
       | Unchecked | Confirmed | Withheld _ | Ended ->
         publish t (Withheld error.P.Error.code) (Unavailable error))
    | Ok rows ->
      (match Profile_delivery.resolve rows ~still_current:true t.profile with
       | Current _ ->
         (match t.status with
          | Confirmed -> ()
          | Unchecked | Withheld _ | Ended -> publish t Confirmed Current)
       | Replaced next -> publish t Ended (Changed (Some next))
       | Forgotten -> publish t Ended (Changed None)
       | Retired -> ()))
;;

let failed t error = if visible t then publish t Ended (Monitoring_failed error)
