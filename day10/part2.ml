let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let range a b = Seq.init (b-a) (fun i -> a+i)


let rec max_map f init list =
  match list with
  | [] -> init
  | hd::tl -> max (f hd) (max_map f init tl)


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


let in_bounds i j r c = 0 <= i && i < r && 0 <= j && j < c


let offsets = [1,0; 0,1; -1,0; 0,-1]


type ('r, 'a) loop_case = Stop of 'r | Continue of 'a

let rec loop x f =
  match f x with
  | Stop r -> r
  | Continue y -> loop y f


let compute_heuristic_table a r c =
  let robots_end =
    range 0 r |> Seq.concat_map (fun i ->
      range 0 c |> Seq.filter_map (fun j ->
        if a.(i*c + j) = 'S' then
          Some (i, j)
        else None))
    |> List.of_seq in

  let heuristic_table = Array.make (r*c) (-1) in

  robots_end |> List.iter (fun (i, j) ->
    heuristic_table.(i*c + j) <- 0);

  loop (0, robots_end) (fun (d, current) ->
    if List.is_empty current then
      Stop ()
    else
      let next =
        current |> List.concat_map (fun (i, j) ->
          offsets |> List.filter_map (fun (oi, oj) ->
            let (ni, nj) = (i+oi, j+oj) in
            if in_bounds ni nj r c &&
               a.(ni*c + nj) <> '#' &&
               heuristic_table.(ni*c + nj) = -1
            then 
              let () = heuristic_table.(ni*c + nj) <- d+1 in
              Some (ni, nj)
            else
              None)) in
      Continue (d+1, next));

  heuristic_table


let compute_heuristic heuristic_table r c robots =
  max_map (fun (i, j) -> heuristic_table.(i*c + j)) 0 robots


module AStarNode = struct
  type t = int * int * (int * int) list
  let compare (f1, _, _) (f2, _, _) = f1 - f2
end

module AStarPQ = Pqueue.MakeMin(AStarNode)

let navigate_robots_to_safety a r c robots_start =
  let heuristic_table = compute_heuristic_table a r c in

  let distance = Hashtbl.create 0 in

  let pq = AStarPQ.create () in
  AStarPQ.add pq (0, 0, robots_start);

  loop 0 (fun iterations ->
    let (f, g, robots) = AStarPQ.get_min_elt pq in
    let () = AStarPQ.remove_min pq in

    if robots |> List.for_all (fun (i, j) -> a.(i*c + j) = 'S') then
      Stop g
    else
      let () =
        if not (Hashtbl.mem distance robots) then (
          Hashtbl.replace distance robots g;

          offsets |> List.iter (fun (oi, oj) -> 
            let next_robots =
              robots |> List.map (fun (i, j) ->
                let (ni, nj) = (i+oi, j+oj) in
                if in_bounds ni nj r c && a.(ni*c + nj) <> '#' then
                  (ni, nj)
                else (i, j)) in

            let next_g = g + 1 in
            let next_h = compute_heuristic heuristic_table r c next_robots in
            let next_f = next_g + next_h in

            AStarPQ.add pq (next_f, next_g, next_robots);
          );
        ) in
      Continue (iterations + 1))


let solve_region (a, r, c) =
  (* Printf.printf "about to solve %d x %d region...\n" r c; *)
  (* flush stdout; *)
  let robots =
    range 0 r |> Seq.concat_map (fun i ->
      range 0 c |> Seq.filter_map (fun j ->
        if a.(i*c + j) = '@' then
          Some (i, j)
        else None))
    |> List.of_seq in
  let d = navigate_robots_to_safety a r c robots in
  (* Printf.printf "solved it in %d steps\n" d; *)
  d


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let regions =
    split_at_all String.is_empty input
    |> List.map parse_region in

  regions
  |> List.map solve_region
  |> List.fold_left ( * ) 1
  |> Printf.printf "%d\n"
