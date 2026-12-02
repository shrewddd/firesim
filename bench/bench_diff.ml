let baseline = "bench/baseline.txt"
let current = "bench/current.txt"

type row = { name : string; time : string }

let read_lines file =
  let contents = In_channel.with_open_text file In_channel.input_all in
  String.split_on_char '\n' contents

let split_line line =
  String.split_on_char ' ' line |> List.filter (fun word -> word <> "")

let parse_line line =
  match split_line line with
  | [ name; size; time; _; _; _; _ ] -> Some { name = name ^ " " ^ size; time }
  | _ -> None

let read_rows file = List.filter_map parse_line (read_lines file)

let to_ns time =
  Scanf.sscanf time "%f%s" (fun number unit ->
      match unit with
      | "ns" -> number
      | "us" -> number *. 1e3
      | "ms" -> number *. 1e6
      | "s" -> number *. 1e9
      | _ -> failwith ("unknown time unit: " ^ time))

let print_change before after =
  let change = ((to_ns after.time /. to_ns before.time) -. 1.) *. 100. in
  Printf.printf "%-16s %10s -> %10s %+7.1f%%\n" after.name before.time
    after.time change

let () =
  let old_rows = read_rows baseline in
  let new_rows = read_rows current in
  List.iter
    (fun after ->
      match List.find_opt (fun before -> before.name = after.name) old_rows with
      | Some before -> print_change before after
      | None -> Printf.printf "%-16s not in baseline\n" after.name)
    new_rows
