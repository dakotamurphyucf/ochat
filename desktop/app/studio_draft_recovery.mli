open! Core
module Checkpoint = Desktop_draft_checkpoint
module Files = Studio_workspace_files.Workspace_files
module Member = Source.Portable_path
module P = Agent_protocol

type named =
  { profile : Chatml_source.Digest.t
  ; server : P.Id.Server.t
  ; root : Chatml_source.Digest.t
  ; project : Member.t
  ; selection : P.Authoring.Context.Selection.t
  ; inventory : Chatml_source.Digest.t
  }
[@@deriving equal]

type origin =
  | Local
  | Named of named
[@@deriving equal]

type placement =
  | Editor
  | Backup
[@@deriving equal]

type member =
  { path : Member.t
  ; placement : placement
  }
[@@deriving equal]

type t
type candidate

(** Look up only the small manifest for the freshly admitted directory. No
    source bytes are read. An unrecognized old schema remains unavailable. *)
val open_folder : Checkpoint.t -> Files.t -> (t option, string) result

val origin : t -> origin option
val initial : t -> member option
val has_candidate : t -> member -> bool
val candidate : t -> member -> (candidate option, string) result

(** Read an exact candidate and recheck [current] on both sides of the
    operation. For Named this predicate must still admit the original binding
    and current project inventory checked by the live authoring owner. *)
val read : candidate -> current:(unit -> bool) -> (Studio_draft_record.t, string) result

(** Retire only the exact candidate after a successful Save or explicit
    Discard. Reading, opening and hiding never retire an earlier checkpoint. *)
val retire : candidate -> current:(unit -> bool) -> (unit, string) result

(** Advance the review generation after discarding a live copy which was never
    eligible for Keep, without deleting another authority's stored drafts. *)
val discard_unrecorded : t -> (Checkpoint.change list, string) result

val prepare_changes
  :  t
  -> origin:origin
  -> initial:Member.t option
  -> [ `Keep of (member * Studio_draft_record.t) list | `Discard of member list ]
  -> (Checkpoint.change list, string) result
