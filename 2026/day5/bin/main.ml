let transfer from too num = let char_seq = String.to_seq (Int.to_string num) in
  let new_chars = Seq.map (fun a -> if a == from then too else a) char_seq in
  int_of_string (String.of_seq new_chars)

let op_thing oper v num = oper num v

let oct_of num = int_of_string (Printf.sprintf "%o" num)

let append_num nval num = int_of_string (Printf.sprintf "%d%d" num nval)

let backspace num = let seq_string = List.of_seq (String.to_seq (Printf.sprintf "0%d" num)) in 
  List.rev seq_string |> List.drop 1 |> List.rev |> List.to_seq |> String.of_seq |> int_of_string


let opts = [transfer '1' '9'; op_thing ( * ) 7; oct_of; transfer '0' '9'; append_num 3; backspace; op_thing ( * ) 9; op_thing (/) 2; append_num 6]

let seen_vals = Hashtbl.create 16

let rec populate_n_times table n value =
  Hashtbl.replace table value ();
  match n with 
    | 0 -> ()
    | _ -> List.iter (fun operation -> 
      populate_n_times table (n - 1) (operation value)
    ) opts
  
let () = populate_n_times seen_vals 3 0

let total = Hashtbl.to_seq seen_vals |> Seq.map (fun (a, b) -> a) |> Seq.fold_left ( + ) 0

let () = Printf.printf "Result is %d\n" total

let rec populate_all_times table value =
  match Hashtbl.find_opt table value with
    | Some(_) -> ()
    | None -> 
      Hashtbl.replace table value ();
      List.iter (fun operation -> 
          populate_all_times table (let next = operation value in
            if next > 9999 then value else next
          )
      ) opts

let seen_vals = Hashtbl.create 16

let () = populate_all_times seen_vals 0
let total = Hashtbl.to_seq seen_vals |> Seq.map (fun (a, b) -> a) |> Seq.fold_left ( + ) 0

let () = Printf.printf "Result is %d\n" total