let seed = 2718281828459045235
let seed = 3141592653589793238
let matrix_size = 40
let density = 0.624917

let () =
  let r = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state:r ~size:matrix_size ~density () in
  Fire.to_string f ~size:matrix_size;
  print_newline ();
  ignore (read_line ());
  let t = Fire.percolates f ~size:matrix_size in
  Fire.to_string f ~size:matrix_size;
  Printf.printf "%b\n" t
