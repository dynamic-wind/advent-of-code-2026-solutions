let range a b =
  List.init (b - a) (fun k -> a + k)


let rec count f l =
  match l with
  | [] -> 0
  | hd::tl -> (if f hd then 1 else 0) + (count f tl)


let det_3_by_3 a11 a12 a13 a21 a22 a23 a31 a32 a33 =
    a11*a22*a33 + a12*a23*a31 + a21*a32*a13
  - a13*a22*a31 - a12*a21*a33 - a23*a32*a11


let (/!) a b =
  assert (a mod b = 0);
  a / b


let solve_3_by_3 a11 a12 a13 a21 a22 a23 a31 a32 a33 b1 b2 b3 =
  let d = det_3_by_3 a11 a12 a13 a21 a22 a23 a31 a32 a33 in
  let x1 = (det_3_by_3  b1 a12 a13  b2 a22 a23  b3 a32 a33) /! d in
  let x2 = (det_3_by_3 a11  b1 a13 a21  b2 a23 a31  b3 a33) /! d in
  let x3 = (det_3_by_3 a11 a12  b1 a21 a22  b2 a31 a32  b3) /! d in
  (x1, x2, x3)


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
  let upper_bound = 
    instruction_manual |> List.map (fun (light, connected) ->
      max light (maximum connected))
    |> maximum in

  let adjacency_list = Array.make upper_bound [] in

  instruction_manual |> List.iter (fun (light, connected) ->
    connected |> List.iter (fun other -> 
      adjacency_list.(light-1) <- (other-1) :: adjacency_list.(light-1);
      adjacency_list.(other-1) <- (light-1) :: adjacency_list.(other-1)));

  let n = Array.to_list adjacency_list |> count (fun adjacents ->
    not (List.is_empty adjacents)) in
  let side_length = float_of_int n |> sqrt |> int_of_float in

  let coords = Array.make upper_bound None in

  let adjacents u = List.length adjacency_list.(u) in

  let is_corner u = adjacents u = 2 in
  let a_corner = range 0 upper_bound |> List.find is_corner in

  let not_visited u = Option.is_none coords.(u) in

  let visited u = Option.is_some coords.(u) in
  let visited_adjacents u = count visited adjacency_list.(u) in

  let rec scan_column i j u =
    coords.(u) <- Some (i, j);

    if j < side_length-1 then
      let next_in_col =
        if i = 0 && j = 0 then
          List.hd adjacency_list.(u)
        else if i = 0 && j > 0 then
          let is_next_in_col w =
            not_visited w && adjacents w <= 3 in

          assert ((count is_next_in_col adjacency_list.(u)) = 1);
          List.find is_next_in_col adjacency_list.(u)
        else if i < side_length-1 && j = 0 then
          let is_next_in_col w =
            not_visited w && adjacents w = 4 in

          assert ((count is_next_in_col adjacency_list.(u)) = 1);
          List.find is_next_in_col adjacency_list.(u)
        else if i < side_length-1 && j > 0 then
          let is_next_in_col w =
            not_visited w && visited_adjacents w = 2 in

          assert ((count is_next_in_col adjacency_list.(u)) = 1);
          List.find is_next_in_col adjacency_list.(u)
        else if i = side_length-1 then
          let is_next_in_col w =
            not_visited w in

          assert ((count is_next_in_col adjacency_list.(u)) = 1);
          List.find is_next_in_col adjacency_list.(u)
        else assert false in

      scan_column i (j+1) next_in_col in

  let rec scan_row i u =
    scan_column i 0 u;
    if i < side_length-1 then
      let is_next_in_row w = not_visited w in
      let next_in_row = List.find is_next_in_row adjacency_list.(u) in
      assert ((count is_next_in_row adjacency_list.(u)) = 1);
      scan_row (i+1) next_in_row in

  scan_row 0 a_corner;

  (*
    [ a b ] [x1] + [e] = [z1]
    [ c d ] [y1] + [f] = [w1]
    
    [ a b ] [x2] + [e] = [z2]
    [ c d ] [y2] + [f] = [w2]
    
    [ a b ] [x3] + [e] = [z3]
    [ c d ] [y3] + [f] = [w3]
    
    x1*a + y1*b + e = z1
    x2*a + y2*b + e = z2
    x3*a + y3*b + e = z3
    
    x1*c + y1*d + f = w1
    x2*c + y2*d + f = w2
    x3*c + y3*d + f = w3
  *)

  let (x1, y1) = Option.get coords.(0) in
  let (z1, w1) = (47, 30) in
  let (x2, y2) = Option.get coords.(1) in
  let (z2, w2) = (29, 59) in
  let (x3, y3) = Option.get coords.(2) in
  let (z3, w3) = (56, 35) in

  let (a, b, e) = solve_3_by_3 x1 y1 1 x2 y2 1 x3 y3 1 z1 z2 z3 in
  let (c, d, f) = solve_3_by_3 x1 y1 1 x2 y2 1 x3 y3 1 w1 w2 w3 in

  let (x4, y4) = Option.get coords.(2026-1) in

  Printf.printf "%d,%d\n" (x4*a + y4*b + e) (x4*c + y4*d + f)
