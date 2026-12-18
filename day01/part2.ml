let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> int_of_string line :: read_input c


let make_histogram list =
  let r = Hashtbl.create 0 in

  list |> List.iter (fun k ->
    let count = Option.value (Hashtbl.find_opt r k) ~default:0 in
    Hashtbl.replace r k (count + 1));

  Hashtbl.to_seq r |> List.of_seq


let () =
  let nums = In_channel.with_open_text "input.txt" read_input in
  let hist = make_histogram nums in

  let freq_cmp (k1, c1) (k2, c2) =
    if c1 <> c2 then c1 - c2 else k1 - k2 in

  let bottom_3 = List.sort freq_cmp hist
    |> List.take 3
    |> List.map fst in

  List.fold_left ( * ) 1 bottom_3
  |> Printf.printf "%d\n"
