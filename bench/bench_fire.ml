open Core_bench

let seed = 3141592653589793238
let sizes = [ 64; 512; 4096 ]

let generate size =
  let random_state = Random.State.make [| seed |] in
  Fire.generate_forest ~random_state ~size ~density:0.6 ()

let ignite size =
  let f = generate size in
  Fire.ignite f ~size

let spread size =
  let f = generate size in
  let q = Fire.ignite f ~size in
  Fire.spread f ~size ~from:q

let percolates size =
  let f = generate size in
  Fire.percolates f ~size

let bench size =
  let test name f =
    Bench.Test.create ~name:(Printf.sprintf "%s %d" name size) (fun () ->
        f size)
  in

  Command_unix.run
    (Bench.make_command
       [
         test "generate" generate;
         test "ignite" ignite;
         test "spread" spread;
         test "percolate" percolates;
       ])

let () = List.iter bench sizes
