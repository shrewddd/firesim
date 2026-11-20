val generate_forest :
  ?random_state:Random.State.t ->
  size:int ->
  density:float ->
  unit ->
  int array array

val ignite : int array array -> (int * int) Queue.t
val spread : int array array -> from:(int * int) Queue.t -> unit
val percolates : int array array -> bool
val to_string : int array array -> unit
