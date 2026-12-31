(** Typed failures produced by the durable agent store. *)

include module type of struct
  include Ochat_durable_file.Error
end

(** [to_protocol_error t] maps a store failure to a stable transport error. *)
val to_protocol_error : t -> Agent_protocol.Error.t
