open! Core
module P = Agent_protocol
module Share = P.Recovery_note_share_control

type selection =
  | Owned of Share.Selection.t
  | Received of Share.Reference.t
[@@deriving equal]

type body =
  | Closed
  | Opening of selection
  | Open of selection * string

type 'a request =
  selection
  -> still_selected:(unit -> bool)
  -> apply:(('a, P.Error.t) result -> unit)
  -> unit

type access =
  { current : unit -> bool
  ; allowed : selection -> bool
  ; read : string request
  ; verify : bool request
  ; now : unit -> Mtime.t
  ; after : float -> (unit -> unit) -> unit
  ; changed : unit -> unit
  ; read_failed : unit -> unit
  ; access_lost : unit -> unit
  }

type lease =
  { mutable verified_at : Mtime.t
  ; mutable verifying : bool
  }

type attempt =
  { selection : selection
  ; mutable opened : (string * lease) option
  }

type t = attempt option ref

let create () = ref None

let close t =
  Option.iter !t ~f:(fun attempt -> attempt.opened <- None);
  t := None
;;

let reconcile t ~allowed =
  if Option.exists !t ~f:(fun attempt -> not (allowed attempt.selection)) then close t
;;

let lease_duration = Mtime.Span.of_uint64_ns 3_000_000_000L

let fresh access lease =
  let now = access.now () in
  Mtime.compare now lease.verified_at >= 0
  && Mtime.Span.compare (Mtime.span lease.verified_at now) lease_duration < 0
;;

let allowed access attempt = access.current () && access.allowed attempt.selection

let present t access =
  match !t with
  | Some attempt when allowed access attempt ->
    (match attempt.opened with
     | None -> Opening attempt.selection
     | Some (text, lease) when fresh access lease -> Open (attempt.selection, text)
     | Some _ -> Closed)
  | _ -> Closed
;;

let owns t attempt = Option.exists !t ~f:(phys_equal attempt)

let lose t access =
  close t;
  access.access_lost ();
  access.changed ()
;;

let verify t access attempt lease =
  if not lease.verifying
  then (
    let still_selected () =
      owns t attempt && allowed access attempt && fresh access lease
    in
    lease.verifying <- true;
    access.verify attempt.selection ~still_selected ~apply:(fun result ->
      if owns t attempt
      then (
        lease.verifying <- false;
        match result with
        | Ok true when still_selected () -> lease.verified_at <- access.now ()
        | Ok _ | Error _ -> lose t access)))
;;

let rec monitor t access attempt lease =
  access.after 1. (fun () ->
    if owns t attempt
    then
      if allowed access attempt && fresh access lease
      then (
        verify t access attempt lease;
        if owns t attempt then monitor t access attempt lease)
      else lose t access)
;;

let read t access selection =
  let attempt = { selection; opened = None } in
  if allowed access attempt
  then (
    close t;
    t := Some attempt;
    let still_selected () = owns t attempt && allowed access attempt in
    access.read selection ~still_selected ~apply:(fun result ->
      if owns t attempt
      then (
        match result with
        | Ok text when still_selected () ->
          let lease = { verified_at = access.now (); verifying = false } in
          attempt.opened <- Some (text, lease);
          monitor t access attempt lease;
          access.changed ()
        | Ok _ | Error _ ->
          close t;
          access.read_failed ();
          access.changed ()));
    access.changed ())
;;
