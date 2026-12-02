module Int_map = Map.Make (Int)

let input_file = "input.txt"
let selected_count = 3
let select_greatest = false

let read_numbers filename =
  In_channel.with_open_text filename (fun channel ->
      In_channel.input_lines channel |> List.map int_of_string)

let count_occurrences numbers =
  numbers
  |> List.fold_left
       (fun counts number ->
         let count =
           Option.value ~default:0 (Int_map.find_opt number counts)
         in
         Int_map.add number (count + 1) counts)
       Int_map.empty
  |> Int_map.bindings

let compare_by_frequency ~greatest (left_number, left_count)
    (right_number, right_count) =
  let frequency_order = Int.compare left_count right_count in
  let frequency_order =
    if greatest then -frequency_order else frequency_order
  in
  if frequency_order = 0 then Int.compare left_number right_number
  else frequency_order

let select_numbers ~count ~greatest numbers =
  let frequencies = count_occurrences numbers in
  let sorted =
    List.sort (compare_by_frequency ~greatest) frequencies
  in
  if List.length sorted < count then
    failwith
      (Printf.sprintf "expected at least %d distinct numbers, found %d" count
         (List.length sorted));
  List.take count sorted

let product numbers = List.fold_left ( * ) 1 numbers

let main () =
  let numbers = read_numbers input_file in
  let selected =
    select_numbers ~count:selected_count ~greatest:select_greatest numbers
  in
  List.iter
    (fun (number, frequency) ->
      Printf.printf "%d, %d\n" number frequency)
    selected;
  Printf.printf "The result is %d!\n" (selected |> List.map fst |> product)

let () = main ()
