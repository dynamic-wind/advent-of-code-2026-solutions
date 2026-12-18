let range a b =
  Seq.init (max (b - a) 0) (fun i -> i + a)


let rec map_sum f l =
  match Seq.uncons l with
  | None -> 0
  | Some (hd, tl) -> f hd + map_sum f tl


let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let parse_input input =
  let rows = List.length input in
  let cols = String.length (List.hd input) in

  let input_as_array = Array.of_list input in

  let r = Array.make (rows*cols) false in

  for i = 0 to rows-1 do
    for j = 0 to cols-1 do
      let s = input_as_array.(i) in
      let c = String.get s j in
      r.(i*cols + j) <- (c = '#');
    done;
  done;

  (r, rows, cols)


let is_square a r c i j k =
  a.(i*c + j)
  && a.((i+k)*c + j)
  && a.(i*c + (j+k))
  && a.((i+k)*c + (j+k))


let () =
  let input = In_channel.with_open_text "input.txt" read_input in

  let (a, r, c) = parse_input input in

  range 0 r |> map_sum (fun i ->
    range 0 c |> map_sum (fun j ->
      if a.(i*c + j) then
        range 1 (min (r-i) (c-j)) |> map_sum (fun k ->
          if is_square a r c i j k then 1 else 0)
      else 0
    )
  ) |> Printf.printf "%d\n"
