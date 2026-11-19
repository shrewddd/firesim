let get_emoji n = if n = 0 then "⬛" else if n = 1 then "🟩" else "🔥"

let rec render r c size forest =
  if r < size then
    if c < size then begin
      print_string (get_emoji forest.(r).(c));
      render r (c + 1) size forest
    end
    else begin
      print_newline ();
      render (r + 1) 0 size forest
    end

let seed = 3141592653589793238
let seed = 2718281828459045235
let random = Random.init seed
let matrix_size = 40
let density = 0.5

let () =
  let r = Random.State.make [| seed |] in
  let f = Fire.generate_forest ~random_state: r ~size: matrix_size ~density: density () in
  render 0 0 matrix_size f;
  print_newline ();
  print_newline ();
  ignore (read_line ());
  let t = Fire.percolates f in
  render 0 0 matrix_size f;
  Printf.printf "%b\n" t

