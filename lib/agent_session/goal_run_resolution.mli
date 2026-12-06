(** Pure actual-evidence outcome selection shared by source/reset/recovery and
    normal terminal convergence. Supply the actual prospective Run index after
    retirement. Each changed Goal advances once; all share one catalog revision.
    [preserve_for_review] excludes individually verified durable waits from the
    blanket review hold. Actual outcome settlement still applies to every Goal.
    No user receipt, scheduling or execution authority is constructed. *)
val plan_catalog
  :  ?preserve_for_review:(Agent_protocol.Goal.t -> bool)
  -> Goal_catalog.t
  -> runs:Run_state.t option
  -> hold_for_review:bool
  -> (Goal_catalog.t option, Agent_protocol.Error.t) result
