let vals_specific = In_channel.with_open_text "input.txt" In_channel.input_lines |> List.map String.to_seq |> List.map List.of_seq |> List.map (List.map (fun a -> 
    match a with '.' -> false | '#' -> true | _ -> raise (Failure "unexpected character")
  ))

let nth_opter lst index = if index < 0 then None else List.nth_opt lst index

let get_spot vals x y = Option.map (fun ll -> nth_opter ll y) (nth_opter vals x) |> Option.join |> fun a -> match a with Some(a) -> a | None -> false


let check_spot vals x y n = let individual = get_spot vals in 
individual x y && individual (x + n) y && individual x (y + n) && individual (x + n) (y + n)

let squares_in_spot = List.mapi (fun x l -> List.mapi (fun y ll -> 
  Seq.init (List.length vals_specific) (( + ) 1) |> Seq.map (check_spot vals_specific x y)
) l ) vals_specific

let count = squares_in_spot |> List.map (List.map (List.of_seq))

let res = List.flatten count |> List.flatten |> List.filter Fun.id |> List.length

let () = Printf.printf "The result is %d\n" res

let count_squares_in_spot vals x y acc = 
  let l = List.length vals in 
  let get_i = get_spot vals in
  for right = 1 to l do
    for down = 0 to l do
      if (get_i x y) && (get_i (x + right) (y + down)) && (get_i (x + right - down) (y + down + right)) && (get_i (x - down) (y + right)) 
      then acc := !acc + 1
      else ()
    done
  done

let total_new = ref 0

let l = List.length vals_specific

let () = for x = 0 to l do
  for y = 0 to l do
    count_squares_in_spot vals_specific x y total_new
  done
done

let () = Printf.printf "The result of 2 is %d\n" !total_new