let lines = In_channel.with_open_text "input.txt" In_channel.input_lines

let greatest = false

let table = Hashtbl.create 100

let increment_or_set tbl default key = 
    let next_value = match Hashtbl.find_opt tbl key with 
        | Some(a) -> a + 1
        | None -> default
    in Hashtbl.replace tbl key next_value

let _: unit list = List.map (increment_or_set table 1) lines

let nums = Hashtbl.to_seq table |> List.of_seq |> List.fast_sort (fun (_, a) (_, b) -> if greatest then b - a else a - b)

let first = List.take 3 nums

let _ = List.map (fun (a,b) -> Printf.printf "%s, %d\n" a b) first

let res = first |> List.map (fun (a, _) -> match
    int_of_string_opt a with Some(a) -> a | None -> raise (Failure a)
    ) |> List.fold_left ( * ) 1

let () = Printf.printf "The result is %d!" res