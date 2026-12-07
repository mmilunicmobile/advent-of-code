type specification = 
  | Exact of int * int
  | Relative of int * int * string
  | MirroredOver of string * string (* symbol is a mirrored over b *)
  | Between of string * string

let specs = Hashtbl.create 16

let lines = In_channel.with_open_text "input.txt" In_channel.input_lines

let specifications_of_line line = (match Scanf.sscanf_opt line "%s is at %d,%d" (fun a b c -> (a,b,c)) with 
  | Some(symbol, x, y) -> [(symbol, Exact(x,y))]
  | None -> match Scanf.sscanf_opt line "%s is %d,%d from %s" (fun a b c d -> (a,b,c,d)) with
  | Some(symbol, x, y, other) -> [(symbol, Relative(x,y,other)); (other, Relative(-x,-y,symbol))]
  | None -> match Scanf.sscanf_opt line "%s is between %s and %s" (fun a b c -> (a,b,c)) with
  | Some(symbol, other_a, other_b) -> [
    (symbol, Between(other_a, other_b));
    (other_a, MirroredOver(other_b, symbol));
    (other_b, MirroredOver(other_a, symbol))
    ]
  | None -> raise (Failure "did not match any pattern")) |> List.to_seq

let () = Hashtbl.add_seq specs (List.to_seq lines |> Seq.map specifications_of_line |> Seq.concat )

let coords = Hashtbl.create 16

let end_condition = fun () -> Hashtbl.mem coords "SHOVEL" && Hashtbl.mem coords "X"

let get_coordinates = Hashtbl.find coords

let () = while not (end_condition ()) do
    let changes = ref false in
    Hashtbl.iter (fun symbol spec -> 
      if not (Hashtbl.mem coords symbol) then
      try let (p_x, p_y) as pos = (match spec with
          | Exact(x,y) -> (x,y)
          | Relative(x,y,other) -> 
              let (x_other, y_other) = get_coordinates other in
              (x_other + x, y_other + y)
          | MirroredOver(a, b) ->
              let (a_x, a_y) = get_coordinates a and
                  (b_x, b_y) = get_coordinates b in
              (-(a_x - b_x) + b_x, -(a_y - b_y) + b_y)
          | Between(a,b) ->
              let (a_x, a_y) = get_coordinates a and
                  (b_x, b_y) = get_coordinates b in
                  ((a_x + b_x)/2, (a_y + b_y)/2)
      ) in Hashtbl.replace coords symbol pos; changes := true with Not_found -> ()) specs;
      if not !changes && not (end_condition ()) then (
        Hashtbl.to_seq_keys specs |> Seq.iter (fun i -> if not (Hashtbl.mem coords i) then Printf.printf "%s\n" i);
        raise (Failure "could not find what we were looking for")
        )
  done
  

let shovel_location = get_coordinates "SHOVEL"

let print_position (x,y) = Printf.printf "%d,%d\n" x y

let () = print_position shovel_location
let () = print_position (get_coordinates "X")
