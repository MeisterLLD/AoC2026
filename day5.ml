let seuil n x = if x <= 9999 then x else n

let oct n = 
  n |> Printf.sprintf "%o" |> int_of_string 

let replace n a b =
  n |> string_of_int |> String.replace_all ~sub:(string_of_int a) ~by:(string_of_int b) ~start:0 |> int_of_string

let voisins n = 
  let pot = [ 9*n; replace n 0 5; replace n 1 9; 6*n; 10*n+9; n / 2; 10*n + 6; oct n;  n / 10 ] in  
  List.map (seuil n) pot

let bfs n0 dmax =
  let file = Queue.create() in
  let dist = Hashtbl.create 1024 in 
  Queue.add n0 file;
  Hashtbl.add dist n0 0; 
  while not (Queue.is_empty file) do
    let x = Queue.pop file in 
    let d = Hashtbl.find dist x in
    let vois = voisins x in  
    if d < dmax then 
      List.iter (fun v -> 
        if not (Hashtbl.mem dist v) then begin 
          Queue.add v file; 
          Hashtbl.replace dist v (d+1)
        end
      ) vois 
  done;
  Hashtbl.fold (fun k _ acc -> k + acc) dist 0  
 
let () =
  Printf.printf "Part 1: %d\n" (bfs 0 3);
  Printf.printf "Part 2: %d\n" (bfs 0 max_int)

