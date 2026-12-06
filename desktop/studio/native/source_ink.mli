open! Core
module Rgba = Gpuio.Color_value.Rgba

val string_literal : Rgba.t
val number_literal : Rgba.t
val comment : Rgba.t
val keyword : Rgba.t
val type_label : Rgba.t
val variant : Rgba.t
val punctuation : Rgba.t
val operator : Rgba.t
val module_name : Rgba.t
val member : Rgba.t
val color : Agent_protocol.Authoring.Assistance.Lexical.Role.t -> Rgba.t option

type span =
  { start : int
  ; stop : int
  ; foreground : Rgba.t
  }

(** Merge touching same-color spans. Decline the entire layer on overflow. *)
val coalesce : 'a list -> get:('a -> span option) -> limit:int -> span list option

val native_spans : span list -> Gpuio.Editor_document.Highlight.Spans.t Or_error.t
