(** Editor locations derived from the service's byte evidence and a verified
    source revision. The compiler-native site is always retained. *)

module A = Agent_protocol.Authoring

type index

(** [create] rejects bytes with a different digest or length. *)
val create : A.Source.t -> contents:string -> index option

type exact = private
  { source : A.Source.t
  ; bytes : Chatml_source.Location.t
  ; utf16 : Chatml_editor_position.Range.t
  ; grapheme_column : int
  }

type attribution =
  | Exact of exact
  | Exact_unavailable of A.Analysis.Byte_range.t
  | Approximate of A.Analysis.Byte_range.t
  | External of
      { member : string
      ; digest : Chatml_source.Digest.t
      ; start_byte : int
      ; end_byte : int
      ; admitted : exact option
      }

(** Resolve only the supplied range at the immutable indexed source's exact
    metadata and UTF-8 boundaries. *)
val exact_range
  :  A.Analysis.Byte_range.t
  -> authored:(A.Source.t -> index option)
  -> exact option

type site = private
  { native : A.Analysis.Byte_range.t
  ; attribution : attribution
  }

(** [authored] contains current editor sources. [external_read] may return
    only an independently authorized, uniquely identified read for the
    full member and digest from this context. A successful independent read
    remains external and never becomes a location in the declaring editor. *)
val project
  :  A.Analysis.Site.t
  -> authored:(A.Source.t -> index option)
  -> external_read:(member:string -> digest:Chatml_source.Digest.t -> index option)
  -> site
