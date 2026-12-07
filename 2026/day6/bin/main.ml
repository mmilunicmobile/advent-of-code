let lines = In_channel.with_open_text "input.txt" In_channel.input_lines

let nbors = Hashtbl.create 16
let nodes = Hashtbl.create 16

let add_line_to_table table node_table line =
  match String.split_on_char '-' line with 
  | [first_node; rest] -> (
    let matching_nodes = String.split_on_char ',' rest in
    List.iter (fun node -> 
      Hashtbl.add table first_node node; 
      Hashtbl.add table node first_node; 
      Hashtbl.replace node_table node ()
    ) matching_nodes;
    Hashtbl.replace node_table first_node ()
  )
  | _ -> raise (Failure "Bad Format")

let () = List.iter (add_line_to_table nbors nodes) lines

let node_count = Hashtbl.length nodes

let () = Printf.printf "nodes %d\n" node_count

let isqrt v = int_of_float (sqrt (float_of_int v) +. 0.5)
let side = isqrt node_count

let get_nbors node = Hashtbl.find_all nbors node |> List.sort_uniq String.compare 

let intersect l1 l2 =
  List.filter (fun x -> List.mem x l2) l1

let subtract l1 l2 =
  List.filter (fun x -> not (List.mem x l2)) l1

let () = Printf.printf "Side length %d\n" side

let corners = Hashtbl.to_seq_keys nodes |> Seq.filter (fun n -> get_nbors n |> List.length = 2) |> List.of_seq

let () = List.iter (Printf.printf "val %s ") corners

let corner_to_table corner =
  let table = Hashtbl.create 16 in
  let queue = Queue.create () in
  Hashtbl.replace table corner 0;
  Queue.add corner queue;
  while not (Queue.is_empty queue) do
    let spot = Queue.take queue in
    let distance = Hashtbl.find table spot in
    List.iter
      (fun neighbor ->
        if not (Hashtbl.mem table neighbor) then (
          Hashtbl.replace table neighbor (distance + 1);
          Queue.add neighbor queue
        ))
      (get_nbors spot)
  done;
  table

let dist_maps = List.map corner_to_table corners

let desired_distance = side - 1

let all_nodes = List.of_seq (Hashtbl.to_seq_keys nodes)

let is_node_unidist node = List.map (fun a -> (Hashtbl.find a node) = desired_distance) dist_maps |> List.for_all Fun.id

let center_nodes = List.filter is_node_unidist all_nodes

let () = List.iter (Printf.printf "possible node %s") center_nodes

let () = List.iter (fun a ->
    Printf.printf "corner %s is distance %d\n" a (Hashtbl.find (List.nth dist_maps 0) a)
  ) corners

(*
corner 103 is distance 0
corner 957 is distance 40
corner 1341 is distance 80
corner 369 is distance 40
*)

let get_coords node = 
  let get_dist_from_i i = Hashtbl.find (List.nth dist_maps i) in
  ((get_dist_from_i 0 node + get_dist_from_i 1 node - side) / 2,
  (get_dist_from_i 0 node + get_dist_from_i 3 node - side) / 2)

let print_coords (x,y) = Printf.printf "(%d,%d)\n" x y

let () = List.iter (fun a -> get_coords a |> print_coords) ["1";"2";"3"]

let transform (x,y) = (59-y,x+27)

let () = List.iter (fun a -> get_coords a |> transform |> print_coords) ["1";"2";"3"]

let () = print_coords (get_coords "2026" |> transform)