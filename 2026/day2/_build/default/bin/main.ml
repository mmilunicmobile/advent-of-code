let string_input = In_channel.with_open_text "input.txt" In_channel.input_all

let letter_to_int letter = match letter with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> raise (Failure "Unexpected character")

let letter_to_sort letter = if letter = 'r' then 5 else (letter_to_int letter - 1)

let comp a b = letter_to_sort a - letter_to_sort b

let last_position = ref 0

let parse_instruction state letter = 
  let number = letter_to_int letter in
  let shrunk_pos = !state mod 6 in
  let diff = if shrunk_pos < number then number - shrunk_pos else number - shrunk_pos + 6 in
  state := !state + diff

let () = Seq.iter (parse_instruction last_position) (String.to_seq string_input)

let () = Printf.printf "The answer is %d\n" !last_position

let sorted_input = String.to_seq string_input |> List.of_seq |> List.sort @@ Fun.flip comp |> List.to_seq

let last_position_2 = ref 0
let () = Seq.iter (parse_instruction last_position_2) sorted_input

let () = Printf.printf "The second answer is %d\n" !last_position_2

