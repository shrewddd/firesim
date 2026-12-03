val generate_forest :
  ?random_state:Random.State.t -> size:int -> density:float -> unit -> int array

val ignite : int array -> size:int -> int Queue.t
val spread : int array -> size:int -> from:int Queue.t -> unit
val percolates : int array -> size:int -> bool
val to_string : int array -> size:int -> unit
