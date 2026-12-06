open! Core

type entry =
  { key : string
  ; slot : int
  ; revision : string
  ; digest : string
  }

type t = entry list

val capacity : int
val slots : int
val is_digest : string -> bool
val digest : string -> string
val encode : t -> bytes
val decode : bytes -> t option
val find : t -> string -> entry option
