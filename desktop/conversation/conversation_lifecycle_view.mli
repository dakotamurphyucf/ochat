val controls
  :  Agent_client.Projection.t
  -> stop:(unit -> 'a) option
  -> start:(unit -> 'a) option
  -> cancel:(unit -> 'a) option
  -> 'a Gpuio.View.t list
