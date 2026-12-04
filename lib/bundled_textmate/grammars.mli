(** Compile-time embedded TextMate definitions. Each function installs just the named
    language and its bundled companion grammar, where applicable. *)

val add_ocaml : Registry.registry -> unit Core.Or_error.t
val add_python : Registry.registry -> unit Core.Or_error.t
val add_python_preview : Registry.registry -> unit Core.Or_error.t
val add_rust : Registry.registry -> unit Core.Or_error.t
val add_javascript : Registry.registry -> unit Core.Or_error.t
val add_jsx : Registry.registry -> unit Core.Or_error.t
val add_typescript : Registry.registry -> unit Core.Or_error.t
val add_tsx : Registry.registry -> unit Core.Or_error.t
