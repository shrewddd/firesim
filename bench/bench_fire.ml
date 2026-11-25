open Core_bench

let seed = 3141592653589793238

let generate size =
  let random_state = Random.State.make [| seed |] in
  Fire.generate_forest ~random_state ~size ~density:0.6 ()

let ignite size =
  let f = generate size in
  Fire.ignite f

let spread size =
  let f = generate size in
  let q = Fire.ignite f in
  Fire.spread f ~from:q

let percolates size =
  let f = generate size in
  Fire.percolates f

let () =
  Command_unix.run
    (Bench.make_command
       [
         Bench.Test.create ~name:"generate 64" (fun () -> generate 64);
         Bench.Test.create ~name:"ignite 64" (fun () -> ignite 64);
         Bench.Test.create ~name:"spread 64" (fun () -> spread 64);
         Bench.Test.create ~name:"percolate 64" (fun () -> percolates 64);
         Bench.Test.create ~name:"generate 512" (fun () -> generate 512);
         Bench.Test.create ~name:"ignite 512" (fun () -> ignite 512);
         Bench.Test.create ~name:"spread 512" (fun () -> spread 512);
         Bench.Test.create ~name:"percolate 512" (fun () -> percolates 512);
         Bench.Test.create ~name:"generate 4096" (fun () -> generate 4096);
         Bench.Test.create ~name:"ignite 4096" (fun () -> ignite 4096);
         Bench.Test.create ~name:"spread 4096" (fun () -> spread 4096);
         Bench.Test.create ~name:"percolate 4096" (fun () -> percolates 4096);
       ])
