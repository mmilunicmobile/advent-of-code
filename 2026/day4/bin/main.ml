let ( let+ ) x f = List.map f x
let lines = In_channel.with_open_text "input.txt" In_channel.input_lines

let lines = [String.concat "" lines]

(* let max_len = List.fold_left Int.max Int.min_int (List.map String.length lines) *)

(* let () = Printf.printf "Max length is %d\n" max_len *)
(* it is 8 *)

type state = SNone | SAny | SSome of char 

let merge_states a b = match a with SNone -> SNone | SAny -> b | SSome(c) -> (
  match b with 
  | SSome(d) -> if c = d then SSome(c) else SNone
  | SAny -> SSome(c)
  | SNone -> SNone
)

let states_of_string s = String.to_seq  s |> Seq.map (
  fun a -> match a with
    | '?' -> SAny
    | o -> SSome(o)
)

let states_to_string s optional_char_list = Option.map (fun rest -> match s with 
  | SSome(d) -> Some(d :: rest)
  | SAny -> Some('r' :: rest)
  | SNone -> None
) optional_char_list |> Option.join

let rec get_lowest_compatible_helper i states = 
  let recurs = (Array.make i SAny) in
  Seq.iteri (fun j s -> recurs.(j mod i) <- merge_states recurs.(j mod i) s) states;
  match Array.fold_right states_to_string recurs (Some []) with 
    | Some(char_list) -> String.of_seq @@ List.to_seq char_list
    | None -> get_lowest_compatible_helper (i + 1) states

let get_lowest_compatible states = get_lowest_compatible_helper 1 states

let total = ref 0

let _: unit list = (let+ entry = lines in total := (entry |> states_of_string |> get_lowest_compatible |> String.length) + !total)

let () = Printf.printf "the total value is %d\n" !total