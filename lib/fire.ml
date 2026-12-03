let generate_forest ?random_state ~size ~density () =
  let check =
    match random_state with
    | None -> Random.float
    | Some state -> Random.State.float state
  in
  Array.init_matrix size size (fun _ _ -> if check 1.0 < density then 1 else 0)

let ignite forest =
  let q = Queue.create () in
  Array.mapi_inplace
    (fun i v ->
      if v = 1 then (
        Queue.push (i) q;
        2)
      else v)
    forest.(0);
  q

let rec spread forest ~from:(q : (int) Queue.t) =
  if not (Queue.is_empty q) then (
    let i = Queue.pop q in
    let c = i mod Array.length forest in
    let r = (i - c) / Array.length forest in
    if
      r + 1 >= 0
      && c >= 0
      && r + 1 < Array.length forest
      && c < Array.length forest.(0)
      && forest.(r + 1).(c) = 1
    then (
      forest.(r + 1).(c) <- 2;
      Queue.push ((r + 1) * Array.length forest + c) q);
    if
      r - 1 >= 0
      && c >= 0
      && r - 1 < Array.length forest
      && c < Array.length forest.(0)
      && forest.(r - 1).(c) = 1
    then (
      forest.(r - 1).(c) <- 2;
      Queue.push ((r - 1) * Array.length forest + c) q);
    if
      r >= 0
      && c + 1 >= 0
      && r < Array.length forest
      && c + 1 < Array.length forest.(0)
      && forest.(r).(c + 1) = 1
    then (
      forest.(r).(c + 1) <- 2;
      Queue.push (r * Array.length forest + c + 1) q);
    if
      r >= 0
      && c - 1 >= 0
      && r < Array.length forest
      && c - 1 < Array.length forest.(0)
      && forest.(r).(c - 1) = 1
    then (
      forest.(r).(c - 1) <- 2;
      Queue.push (r * Array.length forest + c - 1) q);
    spread forest ~from:q)

let percolates forest =
  let q = ignite forest in
  spread forest ~from:q;
  let check_burn forest = Array.mem 2 forest.(Array.length forest - 1) in
  check_burn forest

let to_string forest =
  let get_emoji n = if n = 0 then "⬛" else if n = 1 then "🟩" else "🔥" in
  let size = Array.length forest in
  let rec loop r c =
    if r < size then
      if c < size then (
        print_string (get_emoji forest.(r).(c));
        loop r (c + 1))
      else (
        print_newline ();
        loop (r + 1) 0)
  in
  loop 0 0
