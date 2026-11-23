let seed = 3141592653589793238

let%test "generate_forest-01" =
  let random = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state:random ~size:10 ~density:0.0 () in
  f
  = [|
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
  = [|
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
  = [|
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
    [|
      [| 1; 0; 0; 1; 1 |];
      [| 1; 1; 0; 0; 0 |];
      [| 0; 1; 1; 0; 0 |];
      [| 1; 1; 1; 1; 1 |];
      [| 0; 0; 1; 0; 0 |];
      [| 0; 1; 1; 0; 0 |];
    |]
  in
  let q = Fire.ignite f in
  q |> Queue.to_seq |> List.of_seq = [ (0, 0); (0, 3); (0, 4) ]
  && f
     = [|
         [| 2; 0; 0; 2; 2 |];
         [| 1; 1; 0; 0; 0 |];
         [| 0; 1; 1; 0; 0 |];
         [| 1; 1; 1; 1; 1 |];
         [| 0; 0; 1; 0; 0 |];
         [| 0; 1; 1; 0; 0 |];
       |]

let%test "ignite-02" =
  let f =
    [|
      [| 0; 0; 0; 0; 0 |];
      [| 1; 1; 0; 0; 0 |];
      [| 0; 1; 1; 0; 0 |];
      [| 1; 1; 1; 1; 1 |];
      [| 0; 0; 1; 0; 0 |];
      [| 0; 1; 1; 0; 0 |];
    |]
  in
  let q = Fire.ignite f in
  q |> Queue.to_seq |> List.of_seq = []
  && f
     = [|
         [| 0; 0; 0; 0; 0 |];
         [| 1; 1; 0; 0; 0 |];
         [| 0; 1; 1; 0; 0 |];
         [| 1; 1; 1; 1; 1 |];
         [| 0; 0; 1; 0; 0 |];
         [| 0; 1; 1; 0; 0 |];
       |]

let%test "ignite-03" =
  let f =
    [|
      [| 0; 0; 0; 0; 1 |];
      [| 1; 1; 0; 0; 1 |];
      [| 0; 1; 1; 0; 1 |];
      [| 1; 1; 1; 1; 1 |];
      [| 0; 0; 1; 0; 1 |];
      [| 0; 1; 1; 0; 1 |];
    |]
  in
  let q = Fire.ignite f in
  q |> Queue.to_seq |> List.of_seq = [ (0, 4) ]
  && f
     = [|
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
  let q = Fire.ignite f in
  Fire.spread f ~from:q;
  f
  = [|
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
  let q = Fire.ignite f in
  Fire.spread f ~from:q;
  f
  = [|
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
  let r = Fire.percolates f in
  f
  = [|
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
  not (Fire.percolates f)
