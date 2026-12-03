let seed = 3141592653589793238

(* The forest is one flat array; tests write it as rows to stay readable. *)
let flat rows = Array.concat (Array.to_list rows)

let%test "generate_forest-01" =
  let random = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state:random ~size:10 ~density:0.0 () in
  f
  = flat
      [|
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
        [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
      |]

let%test "generate_forest-02" =
  let random = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state:random ~size:10 ~density:1.0 () in
  f
  = flat
      [|
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 1; 1; 1; 1; 1; 1; 1 |];
      |]

let%test "generate_forest-03" =
  let random = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state:random ~size:10 ~density:0.5 () in
  f
  = flat
      [|
        [| 1; 1; 0; 1; 0; 0; 0; 1; 1; 0 |];
        [| 0; 0; 1; 0; 1; 1; 1; 1; 1; 1 |];
        [| 1; 0; 1; 1; 0; 0; 0; 0; 1; 0 |];
        [| 0; 1; 1; 1; 1; 0; 1; 1; 1; 0 |];
        [| 0; 1; 0; 0; 1; 0; 0; 1; 1; 0 |];
        [| 1; 0; 1; 1; 1; 0; 1; 0; 1; 0 |];
        [| 0; 1; 0; 0; 0; 0; 0; 0; 1; 1 |];
        [| 0; 1; 0; 1; 1; 1; 1; 1; 1; 1 |];
        [| 1; 1; 1; 0; 1; 0; 0; 1; 1; 1 |];
        [| 1; 1; 1; 1; 0; 1; 0; 1; 1; 1 |];
      |]

let%test "ignite-01" =
  let f =
    flat
      [|
        [| 1; 0; 0; 1; 1 |];
        [| 1; 1; 0; 0; 0 |];
        [| 0; 1; 1; 0; 0 |];
        [| 1; 1; 1; 1; 1 |];
        [| 0; 0; 1; 0; 0 |];
        [| 0; 1; 1; 0; 0 |];
      |]
  in
  let q = Fire.ignite f ~size:5 in
  q |> Queue.to_seq |> List.of_seq = [ 0; 3; 4 ]
  && f
     = flat
         [|
           [| 2; 0; 0; 2; 2 |];
           [| 1; 1; 0; 0; 0 |];
           [| 0; 1; 1; 0; 0 |];
           [| 1; 1; 1; 1; 1 |];
           [| 0; 0; 1; 0; 0 |];
           [| 0; 1; 1; 0; 0 |];
         |]

let%test "ignite-02" =
  let f =
    flat
      [|
        [| 0; 0; 0; 0; 0 |];
        [| 1; 1; 0; 0; 0 |];
        [| 0; 1; 1; 0; 0 |];
        [| 1; 1; 1; 1; 1 |];
        [| 0; 0; 1; 0; 0 |];
        [| 0; 1; 1; 0; 0 |];
      |]
  in
  let q = Fire.ignite f ~size:5 in
  q |> Queue.to_seq |> List.of_seq = []
  && f
     = flat
         [|
           [| 0; 0; 0; 0; 0 |];
           [| 1; 1; 0; 0; 0 |];
           [| 0; 1; 1; 0; 0 |];
           [| 1; 1; 1; 1; 1 |];
           [| 0; 0; 1; 0; 0 |];
           [| 0; 1; 1; 0; 0 |];
         |]

let%test "ignite-03" =
  let f =
    flat
      [|
        [| 0; 0; 0; 0; 1 |];
        [| 1; 1; 0; 0; 1 |];
        [| 0; 1; 1; 0; 1 |];
        [| 1; 1; 1; 1; 1 |];
        [| 0; 0; 1; 0; 1 |];
        [| 0; 1; 1; 0; 1 |];
      |]
  in
  let q = Fire.ignite f ~size:5 in
  q |> Queue.to_seq |> List.of_seq = [ 4 ]
  && f
     = flat
         [|
           [| 0; 0; 0; 0; 2 |];
           [| 1; 1; 0; 0; 1 |];
           [| 0; 1; 1; 0; 1 |];
           [| 1; 1; 1; 1; 1 |];
           [| 0; 0; 1; 0; 1 |];
           [| 0; 1; 1; 0; 1 |];
         |]

let%test "spread-01" =
  let random = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state:random ~size:10 ~density:0.5 () in
  let q = Fire.ignite f ~size:10 in
  Fire.spread f ~size:10 ~from:q;
  f
  = flat
      [|
        [| 2; 2; 0; 2; 0; 0; 0; 2; 2; 0 |];
        [| 0; 0; 1; 0; 2; 2; 2; 2; 2; 2 |];
        [| 1; 0; 1; 1; 0; 0; 0; 0; 2; 0 |];
        [| 0; 1; 1; 1; 1; 0; 2; 2; 2; 0 |];
        [| 0; 1; 0; 0; 1; 0; 0; 2; 2; 0 |];
        [| 1; 0; 1; 1; 1; 0; 1; 0; 2; 0 |];
        [| 0; 1; 0; 0; 0; 0; 0; 0; 2; 2 |];
        [| 0; 1; 0; 2; 2; 2; 2; 2; 2; 2 |];
        [| 1; 1; 1; 0; 2; 0; 0; 2; 2; 2 |];
        [| 1; 1; 1; 1; 0; 1; 0; 2; 2; 2 |];
      |]

let%test "spread-02" =
  let random = Random.State.make [| 6 |] in
  let f = Fire.generate_forest ~random_state:random ~size:6 ~density:0.6 () in
  let q = Fire.ignite f ~size:6 in
  Fire.spread f ~size:6 ~from:q;
  f
  = flat
      [|
        [| 2; 0; 2; 2; 2; 0 |];
        [| 2; 2; 2; 0; 0; 0 |];
        [| 2; 2; 2; 0; 2; 0 |];
        [| 2; 0; 2; 2; 2; 0 |];
        [| 0; 0; 0; 0; 0; 1 |];
        [| 0; 0; 0; 1; 1; 1 |];
      |]

let%test "percolates-01" =
  let random = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state:random ~size:10 ~density:0.5 () in
  let r = Fire.percolates f ~size:10 in
  f
  = flat
      [|
        [| 2; 2; 0; 2; 0; 0; 0; 2; 2; 0 |];
        [| 0; 0; 1; 0; 2; 2; 2; 2; 2; 2 |];
        [| 1; 0; 1; 1; 0; 0; 0; 0; 2; 0 |];
        [| 0; 1; 1; 1; 1; 0; 2; 2; 2; 0 |];
        [| 0; 1; 0; 0; 1; 0; 0; 2; 2; 0 |];
        [| 1; 0; 1; 1; 1; 0; 1; 0; 2; 0 |];
        [| 0; 1; 0; 0; 0; 0; 0; 0; 2; 2 |];
        [| 0; 1; 0; 2; 2; 2; 2; 2; 2; 2 |];
        [| 1; 1; 1; 0; 2; 0; 0; 2; 2; 2 |];
        [| 1; 1; 1; 1; 0; 1; 0; 2; 2; 2 |];
      |]
  && r = true

let%test "percolates-02" =
  let random = Random.State.make [| 6 |] in
  let f = Fire.generate_forest ~random_state:random ~size:6 ~density:0.6 () in
  not (Fire.percolates f ~size:6)
