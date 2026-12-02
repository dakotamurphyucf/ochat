(** First-launch view while no runtime supplies a catalog. Features can replace
    this slot with the authorized library without changing the shell. *)
val unavailable
  :  resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> Workbench.content
