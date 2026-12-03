let generate_forest ?random_state ~size ~density () =
  let check =
    match random_state with
    | None -> Random.float
    | Some state -> Random.State.float state
  in
  Array.init (size * size) (fun _ -> if check 1.0 < density then 1 else 0)

let ignite forest ~size =
  let q = Queue.create () in
  for i = 0 to size - 1 do
    if forest.(i) = 1 then (
      forest.(i) <- 2;
      Queue.push i q)
  done;
  q

let rec spread forest ~size ~from:(q : int Queue.t) =
  if not (Queue.is_empty q) then (
    let i = Queue.pop q in
    let c = i mod size in
    if i + size < Array.length forest && forest.(i + size) = 1 then (
      forest.(i + size) <- 2;
      Queue.push (i + size) q);
    if i - size >= 0 && forest.(i - size) = 1 then (
      forest.(i - size) <- 2;
      Queue.push (i - size) q);
    if c + 1 < size && forest.(i + 1) = 1 then (
      forest.(i + 1) <- 2;
      Queue.push (i + 1) q);
    if c - 1 >= 0 && forest.(i - 1) = 1 then (
      forest.(i - 1) <- 2;
      Queue.push (i - 1) q);
    spread forest ~size ~from:q)

let percolates forest ~size =
  let q = ignite forest ~size in
  spread forest ~size ~from:q;
  let last_row = Array.sub forest (Array.length forest - size) size in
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
