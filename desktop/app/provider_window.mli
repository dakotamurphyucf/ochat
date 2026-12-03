module P = Agent_protocol
module Dto = P.Provider_operator

type t

type phase =
  | Profiles
  | Method of Dto.Login_mode.t
  | Confirm_logout
  | Waiting of Dto.Login_mode.t * Dto.Flow_ref.t * Dto.Private_challenge.t option

type notice =
  | Confirmation of string
  | Information of string
  | Warning of string

type view = private
  { serial : int
  ; host : string
  ; status : Dto.Status_result.t option
  ; profile : Dto.Status_result.profile option
  ; phase : phase
  ; modes : Dto.Login_mode.t list
  ; notice : notice option
  ; busy : bool
  ; unresolved : bool
  ; other_pending : bool
  ; restore_focus : int option
  }

type action =
  | Manage
  | Refresh
  | Choose_profile of Dto.Profile_id.t
  | Choose_mode of Dto.Login_mode.t
  | Sign_in
  | Begin
  | Sign_out
  | Logout
  | Default
  | Open_browser
  | Back

(** Window-retained projection only. All data is withdrawn on route/authority
    loss. Private challenge data lives exclusively in [Waiting]. *)
val create
  :  env:Eio_unix.Stdenv.base
  -> window:Gpuio_eio.App.Window.t
  -> receipts:Provider_receipts.t
  -> ?open_browser:(Uri.t -> bool)
  -> unit
  -> t

val changes : t -> int Bonsai.Cont.t
val view : t -> view option
val dialog : t -> bool
val select : t -> Provider_endpoint.t option -> unit Bonsai.Effect.t
val visit : t -> Ochat_desktop_ui.Workbench.Route.t -> unit Bonsai.Effect.t
val act : t -> view -> action -> unit Bonsai.Effect.t
