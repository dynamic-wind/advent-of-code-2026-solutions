let rec count f l =
  match l with
  | [] -> 0
  | hd::tl -> (if f hd then 1 else 0) + (count f tl)


let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let parse_line line =
  match String.split_on_char '-' line with
  | [left; right] ->
    let connected = String.split_on_char ',' right in
    (int_of_string left, List.map int_of_string connected)
  | _ -> assert false


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let instruction_manual = List.map parse_line input in

  let maximum = List.fold_left max 1 in
  let n =
    instruction_manual |> List.map (fun (light, connected) ->
      max light (maximum connected))
    |> maximum in

  let adjacency_list = Array.make n [] in

  instruction_manual |> List.iter (fun (light, connected) ->
    connected |> List.iter (fun other -> 
      adjacency_list.(light-1) <- (other-1) :: adjacency_list.(light-1);
      adjacency_list.(other-1) <- (light-1) :: adjacency_list.(other-1)));

  let distance_from_edges = Array.make n (-1) in

  let max_distance = (float_of_int n |> sqrt |> int_of_float) / 2 + 1 in

  let neighbors u i =
    let is_inside n =
      let d = distance_from_edges.(n) in
      d = -1 || d = i in
    count is_inside adjacency_list.(u) in

  for i = 0 to max_distance-1 do
    for u = 0 to n-1 do
      if distance_from_edges.(u) = -1 && (neighbors u i) <= 3 then (
        distance_from_edges.(u) <- i;
      );
    done;
  done;

  let accum (i, a) (j, b) =
    if b > a then (j, b) else (i, a) in

  distance_from_edges
  |> Array.mapi (fun i n -> (i, n))
  |> Array.fold_left accum (-1, 0)
  |> fst
  |> fun n -> n + 1
  |> Printf.printf "%d\n"
