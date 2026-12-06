(** Install an explicitly selected, immutable remote Project capture in a fresh
    local workbench directory. Remote source IDs remain provenance. The service
    derives each local path from the verified package-relative inventory. *)

module P = Agent_protocol
module Workspace = Studio_workspace_sources.Workspace_sources
module Files = Studio_workspace_files.Workspace_files
module Path = Source.Portable_path

module Provenance : sig
  type t

  val capture : t -> P.Authoring.Context.Expected.t
  val declaration : t -> Path.t
  val entry : t -> Path.t
  val selection : t -> P.Authoring.Context.Selection.t
end

type plan

(** The caller has selected this exact authenticated, physical Project capture.
    Reads its verified build receipt and the declarations that own selected
    dependencies. It compares every inventory row and resolves only portable
    relative dependency routes within that root. The plan retains metadata for
    the reviewed paths. Remaining source bodies are fetched during installation. *)
val prepare
  :  Workspace.t
  -> Workspace.Capture.t
  -> still_selected:(unit -> bool)
  -> authorize:(unit -> (unit, P.Error.t) result)
  -> (plan, P.Error.t) result

val provenance : plan -> Provenance.t
val members : plan -> Path.t list

(** Exact stable metadata from a fresh, initially unedited capture, including
    the generated lock. The local spelling is never used as host authority. *)
val inventory_fingerprint : plan -> Chatml_source.Digest.t

val verify_member : plan -> Path.t -> (unit, P.Error.t) result

type error =
  | Remote of P.Error.t
  | Local of Files.Error.t

(** Fetch exact immutable source bytes on the original client. Revalidate the
    selected authority and its complete inventory immediately before admitting
    the single local publication. Keep the plan's original selection and
    authorization, and also require the caller's non-suspending
    [still_reviewed] check for the exact destination review. The returned
    workspace borrows [sw] and uses ordinary Observe and Save. *)
val install
  :  plan
  -> sw:Eio.Switch.t
  -> destination:Files.t
  -> name:Files.Copy_name.t
  -> still_reviewed:(unit -> bool)
  -> (Files.t, error) result
