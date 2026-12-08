let generate_forest ?random_state ~size ~density () =
  let check =
    match random_state with
    | None -> Random.float
    | Some state -> Random.State.float state
  in
  Array.init
    ((size + 2) * (size + 2))
    (fun i ->
      let width = size + 2 in
      let r = i / width in
      let c = i mod width in
      if r > 0 && c > 0 && r < width - 1 && c < width - 1 && check 1.0 < density
      then 1
      else 0)

let ignite forest ~size =
  let q = Queue.create () in

  for i = 1 to size do
    if forest.(size + 2 + i) = 1 then (
      forest.(size + 2 + i) <- 2;
      Queue.push (size + 2 + i) q)
  done;
  q

let rec spread forest ~size ~from:(q : int Queue.t) =
  if not (Queue.is_empty q) then (
    let i = Queue.pop q in
    if forest.(i + size + 2) = 1 then (
      forest.(i + size + 2) <- 2;
      Queue.push (i + size + 2) q);
    if forest.(i - size - 2) = 1 then (
      forest.(i - size - 2) <- 2;
      Queue.push (i - size - 2) q);
    if forest.(i + 1) = 1 then (
      forest.(i + 1) <- 2;
      Queue.push (i + 1) q);
    if forest.(i - 1) = 1 then (
      forest.(i - 1) <- 2;
      Queue.push (i - 1) q);
    spread forest ~size ~from:q)

let percolates forest ~size =
  let q = ignite forest ~size in
  spread forest ~size ~from:q;
  let start = Array.length forest - ((size + 2) * 2) in
  let last_row = Array.sub forest start (size + 2) in
  Array.mem 2 last_row

let to_string forest ~size =
  let get_emoji n = if n = 0 then "⬛" else if n = 1 then "🟩" else "🔥" in
  let rec loop r c =
    if r < size then
      if c < size then (
        print_string (get_emoji forest.((r * size) + c));
        loop r (c + 1))
      else (
        print_newline ();
        loop (r + 1) 0)
  in
  loop 0 0
