let baseline = "bench/baseline.txt"
let current = "bench/current.txt"

type row = { name : string; time : string; minor : string; major : string }

let read_lines file =
  let contents = In_channel.with_open_text file In_channel.input_all in
  String.split_on_char '\n' contents

let split_line line =
  String.split_on_char ' ' line |> List.filter (fun word -> word <> "")

let parse_line line =
  match split_line line with
  | [ name; size; time; minor; major; _; _ ] ->
      Some { name = name ^ " " ^ size; time; minor; major }
  | _ -> None

let read_rows file = List.filter_map parse_line (read_lines file)

let to_number text =
  Scanf.sscanf text "%f%s" (fun number unit ->
      match unit with
      | "ns" | "w" -> number
      | "us" | "kw" -> number *. 1e3
      | "ms" | "Mw" -> number *. 1e6
      | "s" | "Gw" -> number *. 1e9
      | _ -> failwith ("unknown unit: " ^ text))

let change before after = ((to_number after /. to_number before) -. 1.) *. 100.

let print_change before after =
  Printf.printf "%-16s time %+7.1f%%   minor %+7.1f%%   major %+7.1f%%\n"
    after.name
    (change before.time after.time)
    (change before.minor after.minor)
    (change before.major after.major)

let () =
  let old_rows = read_rows baseline in
  let new_rows = read_rows current in
  List.iter
    (fun after ->
      match List.find_opt (fun before -> before.name = after.name) old_rows with
      | Some before -> print_change before after
      | None -> Printf.printf "%-16s not in baseline\n" after.name)
    new_rows
