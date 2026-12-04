let vals =
  In_channel.with_open_text "input.txt" In_channel.input_lines
  |> List.map (fun s ->
      Array.init (String.length s) (fun i ->
        match s.[i] with
        | '.' -> false
        | '#' -> true
        | _ -> failwith "unexpected character"))
  |> Array.of_list

let rows = Array.length vals
let cols = Array.length vals.(0)

let get x y =
  x >= 0 && x < rows &&
  y >= 0 && y < cols &&
  vals.(x).(y)

let count = ref 0
let count_axis_aligned = ref 0

let () =
  for x = 0 to rows - 1 do
    for y = 0 to cols - 1 do
      if get x y then
        for r = 1 to rows - 1 - x do
          for d = 0 to min x (cols - 1 - y - r) do
            if get (x + r) (y + d)
            && get (x + r - d) (y + d + r)
            && get (x - d) (y + r)
            then (
              incr count;
              if d = 0 then incr count_axis_aligned
            )
          done
        done
    done
  done

let () =
  Printf.printf "The result of 1 is %d\n" !count_axis_aligned;
  Printf.printf "The result of 2 is %d\n" !count