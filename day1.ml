let count lst =
  let tbl = Hashtbl.create 1024 in
  List.iter (fun x ->
    let n = Option.value (Hashtbl.find_opt tbl x) ~default:0 in
    Hashtbl.replace tbl x (n + 1)) lst;
  tbl

let sort_keys_by_value tbl cmp =
  Hashtbl.to_seq tbl
  |> List.of_seq
  |> List.sort (fun (_, v1) (_, v2) -> cmp v1 v2)
  |> List.map fst

let product = List.fold_left ( * ) 1

let top3_product lst cmp =
  count lst
  |> fun tbl -> sort_keys_by_value tbl cmp
  |> List.take 3
  |> product

let () =
  let input =
    In_channel.with_open_text "input1" In_channel.input_lines
    |> List.map (fun s -> int_of_string (String.trim s))
  in
  Printf.printf "Part 1: %d\n" (top3_product input compare);
  Printf.printf "Part 2: %d\n" (top3_product input (fun a b -> compare b a))
