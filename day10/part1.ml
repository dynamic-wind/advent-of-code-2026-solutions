let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let range a b = Seq.init (b-a) (fun i -> a+i)


let rec sum_map f l =
  match Seq.uncons l with
  | None -> 0
  | Some (hd, tl) -> f hd + sum_map f tl


let rec split_at f l =
  match l with
  | [] -> ([], [])
  | hd::tl ->
    if f hd then
      ([], tl)
    else
      let (start, rest) = split_at f tl in
      (hd::start, rest)


let rec split_at_all f l =
  let (start, rest) = split_at f l in
  if List.is_empty rest then
    [start]
  else
    start :: split_at_all f rest


let parse_region l =
  let r = List.length l in
  let c = String.length (List.hd l) in
  let a = String.concat "" l |> String.to_seq |> Array.of_seq in
  (a, r, c)


let offsets = [1,0; 0,1; -1,0; 0,-1]


type ('r, 'a) loop_case = Stop of 'r | Continue of 'a

let rec loop x f =
  match f x with
  | Stop r -> r
  | Continue y -> loop y f


let (let*) mx f =
  match mx with
  | Stop _ as mx -> mx
  | Continue x -> f x


let rec sequence = function
  | [] -> Continue []
  | mh::lm ->
     let* h = mh in
     let* l = sequence lm in
     Continue (h :: l)


let navigate_robot_to_safety a r c ri rj  =
  loop (0, [ri, rj]) (fun (d, current) ->
    let* next =
      current |> List.concat_map (fun (i, j) ->
        offsets |> List.filter_map (fun (oi, oj) ->
          let (ni, nj) = (i+oi, j+oj) in
          let in_rows = 0 <= ni && ni < r in
          let in_cols = 0 <= nj && nj < c in
          if in_rows && in_cols then
            let e = a.(ni*c + nj) in
            if e = 'S' then
              Some (Stop (d+1))
            else if e = '.' then
              let () = a.(ni*c + nj) <- 'O' in
              Some (Continue (ni, nj))
            else None
          else None))
      |> sequence in
    Continue (d+1, next))


let solve_region (a, r, c) =
  range 0 r |> sum_map (fun i ->
    range 0 c |> sum_map (fun j ->
      if a.(i*c + j) = '@' then
        navigate_robot_to_safety a r c i j
      else 0))


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let regions =
    split_at_all String.is_empty input
    |> List.map parse_region in

  regions
  |> List.map solve_region
  |> List.fold_left ( * ) 1
  |> Printf.printf "%d\n"
