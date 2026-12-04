(** A single app-owned attempt to open the embedded runtime. The attempt stays
    current until its runtime's clients have joined, including after admission. *)
type t

val create : unit -> t
val is_current : t -> t option -> bool

type 'host completion =
  | Superseded
  | Startup_failed
  | Runtime_joined of 'host

val complete : t -> current:t option -> host:'host option -> 'host completion

(** Remove controllers of the joined runtime from the Embedded origin. Report
    whether its active view still needs retiring, even if the corresponding
    owner has already left the pool. *)
val retire_owners
  :  'owner Desktop_session_pool.t
  -> uses_runtime:('owner -> bool)
  -> mounted:'owner option
  -> bool

(** A named browser, including one that is fenced or unavailable, stays in
    its existing scope. An Embedded browser belongs to the one admitted local
    runtime. *)
val retire_catalog : Library_browser.t -> unit
