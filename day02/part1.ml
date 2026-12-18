let rec adjacent_difference = function
  | (x::y::rest) -> (x - y) :: adjacent_difference (y::rest)
  | _ -> []


let roygbv_to_int c = String.index "roygbv" c


let () =
  let line = In_channel.with_open_text "input.txt" input_line in

  line
  |> String.to_seq
  |> List.of_seq
  |> List.cons 'r'
  |> List.map roygbv_to_int
  |> adjacent_difference
  |> List.map (fun x -> (5 - x) mod 6 + 1)
  |> List.fold_left (+) 0
  |> Printf.printf "%d\n"
