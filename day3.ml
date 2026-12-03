let read_lines file =
  let ic = open_in file in
  let rec loop acc =
    match input_line ic with
    | l -> loop (l :: acc)
    | exception End_of_file -> close_in ic; List.rev acc
  in
  loop []

let parse lines =
  let hs = Hashtbl.create 4096 in
  List.iteri
    (fun i l ->
      String.iteri (fun j c -> if c = '#' then Hashtbl.replace hs (i, j) ()) l)
    lines;
  hs

let grid_size hs =
  Hashtbl.fold (fun (i, j) _ m -> max m (max i j)) hs 0


let part1 hs =
  let n = grid_size hs in
  let mem p q = Hashtbl.mem hs (p, q) in
  let count = ref 0 in
  Hashtbl.iter
    (fun (p, q) () ->
      for d = 1 to n - max p q do
        if mem (p + d) q && mem p (q + d) && mem (p + d) (q + d) then incr count
      done)
    hs;
  !count

let part2 hs =
  let n = grid_size hs in
  let mem p q = Hashtbl.mem hs (p, q) in
  let count = ref 0 in
  Hashtbl.iter
    (fun (p, q) _ ->
      for a = 1 to n - p do
        for b = 0 to min p (n - q - a) do
          if mem (p + a) (q + b)
             && mem (p + a - b) (q + a + b)
             && mem (p - b) (q + a)
          then incr count
        done
      done)
    hs;
  !count

let () =
  let hs = parse (read_lines "input3") in
  Printf.printf "%d\n" (part1 hs);
  Printf.printf "%d\n" (part2 hs)
