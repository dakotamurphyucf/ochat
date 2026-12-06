(** Bounded lexical paint spans for editable Markdown source. *)
type role =
  | Heading
  | List_marker
  | Inline_code
  | Link
  | Fence
  | Code_block
  | Front_matter
  | Metadata_key
  | Metadata_value
[@@deriving equal]

(** Visit ordered, disjoint ranges in the original UTF-8 bytes. Text without a
    recognized style is skipped. Scan at most [max_bytes] and emit at most
    [max_tokens] ranges. Leave a line plain when the byte budget cuts it. Fenced
    code can continue to the end of an incomplete draft. The scanner recognizes
    same-line code and links and ordinary block markers without rendering markup
    or resolving links. Offsets preserve original line endings. *)
val iter
  :  string
  -> max_bytes:int
  -> max_tokens:int
  -> f:(role -> start:int -> stop:int -> unit)
  -> unit
