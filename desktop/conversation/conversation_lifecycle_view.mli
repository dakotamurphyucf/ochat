val rows
  :  Agent_client.Projection.t
  -> stop:(unit -> 'a) option
  -> start:(unit -> 'a) option
  -> cancel:(unit -> 'a) option
  -> (Gpuio.Key.t * 'a Gpuio.View.t) list
