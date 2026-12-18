let range a b =
  List.init (max (b - a) 0) (fun i -> i + a)


let rec map_sum f l =
  match l with
  | [] -> 0
  | hd::tl -> f hd + map_sum f tl


let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let parse_input input =
  let rows = List.length input in
  let cols = String.length (List.hd input) in

  let input_as_array = Array.of_list input in
  let r = Array.make (rows*cols) false in

  let () =
    for i = 0 to rows-1 do
      for j = 0 to cols-1 do
        let s = input_as_array.(i) in
        let c = String.get s j in
        r.(i*cols + j) <- (c = '#')
      done
    done in

  (r, rows, cols)


let is_square a r c (i,j,k) =
  a.(i*c + j)
  && a.((i+k)*c + j)
  && a.(i*c + (j+k))
  && a.((i+k)*c + (j+k))


let is_square a r c i j ni nj =

  let in_bounds ti tj =
    0 <= ti && ti < r && 0 <= tj && tj < c in

  let is_square_edge (ti, tj) =
    in_bounds ti tj && a.(ti*c + tj) in

  let (di, dj) = (ni-i, nj-j) in
  let pts = [i, j; ni, nj; i + dj, j - di; ni + dj, nj - di] in

  List.for_all is_square_edge pts


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let (a, r, c) = parse_input input in

  range 0 r |> map_sum (fun i ->
    range 0 c |> map_sum (fun j ->
      if a.(i*c + j) then
        range i r |> map_sum (fun ni ->
          range (j+1) c |> map_sum (fun nj ->
            if is_square a r c i j ni nj then 1 else 0)
        )
      else 0
    )
  ) |> Printf.printf "%d\n"
