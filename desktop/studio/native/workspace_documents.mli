(** Bounded native source ownership. Retained tabs render one unchanged
    native view per open document in [tab_panel]. Selecting or hiding a pane
    changes presentation only. No editable copy of the source is kept here. *)

module Sources = Studio_workspace_sources.Workspace_sources
module Native = Gpuio_eio.Editor_document
module Files = Studio_workspace_files.Workspace_files

type t

type script_capture = private
  { owner : int
  ; owner_guard : Gpuio.Editor_document.Guard.t
  ; script_id : string
  ; environment : string
  ; fingerprint : Chatml_source.Digest.t
  }

type origin =
  | Working_copy
  | Captured of Sources.A.Context.Expected.t
  | Script_capture of script_capture

module Tab : sig
  type t

  val id : t -> int
  val label : t -> string
  val kind : t -> Studio_source_kind.t
  val source : t -> Agent_protocol.Authoring.Source.t
  val origin : t -> origin
  val local : t -> Files.Observation.t option
  val document : t -> Native.t
  val status : t -> Gpuio.Editor_document.Status.t

  (** Latest bounded journal observation. No editable source bytes are retained
      and no second observer is needed. Verify a fresh native snapshot for work. *)
  val source_guard : t -> Gpuio.Editor_document.Guard.t option

  (** Latest observed placement from a native snapshot. A source journal
      interval need not report a remount at the same revision. *)
  val attachment : t -> Gpuio.Editor_document.Attachment.t option

  val pending_lexical : t -> Gpuio.Text_input.Revision.t option
end

val create
  :  Gpuio_eio.App.t
  -> clock:_ Eio.Time.Mono.t
  -> domain_mgr:_ Eio.Domain_manager.t
  -> t

val changes : t -> int Bonsai.Cont.t
val tabs : t -> Tab.t list

(** Tabs that may remain hidden in the current workspace placement. Approval
    loss immediately excludes their native subtree, even if a draft is held. *)
val mountable_tabs : t -> Tab.t list

val current : t -> Tab.t option
val busy : t -> bool
val error : t -> string option
val clear_error : t -> unit
val has_dirty : t -> bool
val confirm_quit : t -> bool Bonsai.Effect.t

module Draft_review : sig
  type documents = t
  type t
  type entry

  (** Review every retained local document, including hidden tabs. A composing
      or unreadable document prevents a successful review. Contents are kept
      only for dirty entries when [keep] is requested. *)
  val prepare : documents -> keep:bool -> (t, string) result Bonsai.Effect.t

  val entries : t -> entry list
  val copy : entry -> int
  val local : entry -> Files.Observation.t
  val selected : entry -> bool
  val tab : entry -> Tab.t
  val dirty : entry -> bool
  val contents : entry -> Gpuio.Editor_document.Contents.t option
  val selection : entry -> Gpuio.Text_input.Selection.t
  val still_current : t -> bool

  (** Reobserve exact native document versions and directed selections. *)
  val recheck : t -> bool Bonsai.Effect.t
end

(** A copy's integer identity is assigned by its one workspace owner.
    Files with the same source ID in separate copies get separate drafts.
    [on_selected] runs only after revealing the admitted document. *)
val open_source
  :  t
  -> copy:int
  -> origin:origin
  -> label:string
  -> Sources.Source.t
  -> still_current:(unit -> bool)
  -> authorized:(unit -> bool)
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

(** Mount a verified read-only script in the authorized declaring tab's copy.
    The caller provides the checked original and member read. The declaration's
    guard fences later semantic requests. The copy grant fences display. *)
val open_script
  :  t
  -> owner:Tab.t
  -> guard:Gpuio.Editor_document.Guard.t
  -> script_id:string
  -> environment:string
  -> fingerprint:Chatml_source.Digest.t
  -> source:Agent_protocol.Authoring.Source.t
  -> contents:string
  -> still_current:(unit -> bool)
  -> authorized:(unit -> bool)
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

(** Admit an explicitly observed local file with its opaque persisted backing.
    The native document remains the sole owner of the draft. *)
val open_local
  :  t
  -> ?focus_editor:bool
  -> copy:int
  -> Files.Observation.t
  -> still_current:(unit -> bool)
  -> authorized:(unit -> bool)
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val backing : Files.Observation.t -> Gpuio.Editor_document.Backing.Version.t

(** Serialize local editor direction changes and closing on the UI domain.
    Custody remains with the exact tab even when selection later changes. *)
val admit_local : t -> Tab.t -> bool

val finish_local : t -> unit
val update_local : t -> Tab.t -> from:Files.Observation.t -> Files.Observation.t -> bool
val update_status : t -> Tab.t -> Native.Snapshot.t -> unit

(** Reconcile an admitted, fresh read with the existing journal observation.
    Use at a known placement boundary, for which the journal has no event. *)
val observe_snapshot : t -> Tab.t -> Native.Snapshot.t -> unit

(** The source journal does not wake on a same-revision remount. Keep one
    paint reconciliation for the current selected tab, and cancel it on [None]
    or replacement. The supplied predicate must still admit the Studio view. *)
val refresh_lexical
  :  t
  -> Gpuio_eio.App.Window.t
  -> Tab.t option
  -> current:(unit -> bool)
  -> unit Bonsai.Effect.t

(** Send the checked lexical layer with the same acknowledged-paint owner as
    the local preview. The supplied predicate must still admit the receipt. *)
val paint_checked_lexical
  :  Tab.t
  -> Native.Snapshot.t
  -> current:(unit -> bool)
  -> spans:Gpuio.Editor_document.Highlight.Spans.t
  -> unit

(** Show only the given authorized copy, retaining other drafts. *)
val select_copy : t -> int option -> unit

val select : t -> Tab.t -> unit Bonsai.Effect.t
val select_for_reveal : t -> Tab.t -> unit Bonsai.Effect.t
val local_tab : t -> copy:int -> Source.Portable_path.t -> Tab.t option

(** Select the exact verified destination without taking editor focus away
    from the originating source link before guarded navigation succeeds. *)
val select_for_trace : t -> Tab.t -> current:(unit -> bool) -> int option Bonsai.Effect.t

val focus_trace
  :  t
  -> Tab.t
  -> current:(unit -> bool)
  -> still_selected:(unit -> bool)
  -> unit Bonsai.Effect.t

val selection_revision : t -> int
val focus_request : t -> (int * int) option

(** Focus only when the observed request is still active and the exact native
    attachment is available. Mount delivery can span multiple UI frames. *)
val focus_view
  :  t
  -> Gpuio_eio.App.Window.t
  -> Native.View.t
  -> id:int
  -> request:int
  -> unit Bonsai.Effect.t

(** Close a clean tab after native detach. Dirty tabs retain the owner and
    can reopen through their original copy. A changed revision remains open. *)
val close : t -> Tab.t -> unit Bonsai.Effect.t

(** A dirty close only hides after confirming the exact still-current native
    revision. The pending request belongs to that tab and active copy. *)
type close_request

val pending_close : t -> close_request option
val closing_tab : close_request -> Tab.t
val closing_clean_retained_draft : close_request -> bool
val cancel_close : t -> close_request -> unit Bonsai.Effect.t
val keep_draft : t -> close_request -> unit Bonsai.Effect.t
val is_discard : close_request -> bool
val review_discard : t -> close_request -> unit Bonsai.Effect.t
val discard : t -> close_request -> unit Bonsai.Effect.t

(** Reveal only in the active tab of the selected copy at the captured digest
    and exact native attachment/revision. Also accepts a location from an
    analysis of the current draft when its digest matches these exact bytes. *)
val reveal
  :  t
  -> ?current:(unit -> bool)
  -> Tab.t
  -> snapshot:Native.Snapshot.t
  -> Chatml_source.Location.t
  -> (Native.Snapshot.t, Native.Error.t) result Bonsai.Effect.t

(** Scope a kept draft's private checkpoint to successful Save or explicit
    Discard. Opening or hiding the editor leaves the checkpoint in place. *)
val guard_draft_authority : Tab.t -> (unit -> bool) -> unit

val retain_draft_checkpoint
  :  Tab.t
  -> ((unit -> bool) -> (unit, string) result Bonsai.Effect.t)
  -> unit

val release_draft_checkpoint : Tab.t -> unit

val retire_draft_checkpoint
  :  Tab.t
  -> current:(unit -> bool)
  -> (unit, string) result Bonsai.Effect.t
