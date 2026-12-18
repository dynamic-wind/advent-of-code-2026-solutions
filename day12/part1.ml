let count f l =
  let acc s x = s + (if f x then 1 else 0) in
  Seq.fold_left acc 0 l


type ('r, 'a) loop_case = Stop of 'r | Continue of 'a

let rec loop x f =
  match f x with
  | Stop r -> r
  | Continue y -> loop y f


let (let*) mx f =
  match mx with
  | Stop _ as r -> r
  | Continue x -> f x


let rec sequence l =
  match l with
  | [] -> Continue []
  | mh::lm ->
    let* h = mh in
    let* t = sequence lm in
    Continue (h :: t)


type room = {
  name: char;
  recursive: char array;
  mundane: char array;
}


type rooms = {
  rows: int;
  cols: int;
  map: (char, room) Hashtbl.t;
}


let parse_room (s: string): room * int * int =
  let (name, recursive, mundane) =
    match String.split_all ~sep:"\n\n" s with
    | [name; recursive; mundane] -> (name, recursive, mundane)
    | _ -> assert false in

  let parsed_name = Scanf.sscanf name "Room \"%c\":" Fun.id in

  let rows = (String.to_seq recursive |> count (fun c -> c = '\n')) + 1 in
  let cols = String.index recursive '\n' in

  let parse_grid s =
    let is_not_newline c = c <> '\n' in
    String.to_seq s |> Seq.filter is_not_newline |> Array.of_seq in

  let room = {
    name = parsed_name;
    recursive = parse_grid recursive;
    mundane = parse_grid mundane;
  } in

  (room, rows, cols)


let parse_rooms (s: string list): rooms =
  let rooms_list = List.map parse_room s in
  let (_, rows, cols) = List.hd rooms_list in

  rooms_list |> List.iter (fun (_, rows', cols') ->
    assert (rows' = rows && cols' = cols));

  let result = { rows; cols; map = Hashtbl.create 0 } in

  rooms_list |> List.iter (fun (room, _, _) -> 
    Hashtbl.replace result.map room.name room);

  result


let dir_down = 0
let dir_right = 1
let dir_up = 2
let dir_left = 3


let offsets = [1,0;0,1;-1,0;0,-1]


let opposite_dir d =
  if d = dir_down then dir_up
  else if d = dir_right then dir_left
  else if d = dir_up then dir_down
  else if d = dir_left then dir_right
  else assert false


let in_bounds i j r c =
  0 <= i && i < r && 0 <= j && j < c


module Node = struct
  type t = int * int * int * int
  let compare (g1, _, _, _) (g2, _, _, _) = g1 - g2
end

module NodePQ = Pqueue.MakeMin(Node)

let rec move_to_edge cache rooms name level sd td =
  match Hashtbl.find_opt cache (name, level, sd, td) with
  | Some cached -> cached
  | None ->
    let result =
      let (r, c) = (rooms.rows, rooms.cols) in

      let edges = [| r-1, c/2; r/2, c-1; 0, c/2; r/2, 0 |] in

      let (si, sj) = edges.(sd) in
      let (ti, tj) = edges.(td) in

      let room = Hashtbl.find rooms.map name in

      if level = 0 then
        let grid = room.mundane in

        let visited = Array.make (r*c) (-1) in
        let () = visited.(si*rooms.cols + sj) <- 0 in

        loop (0, [si, sj]) @@ fun (d, current) ->
          if List.is_empty current then
            Stop None
          else
            let* next = current |> List.concat_map (fun (i, j) ->
              offsets |> List.filter_map (fun (oi, oj) ->
                let (ni, nj) = (i+oi, j+oj) in
                if (ni, nj) = (ti, tj) then
                  Some (Stop (Some (d+1)))
                else if in_bounds ni nj r c &&
                  grid.(ni*c + nj) = '.' &&
                  visited.(ni*c + nj) = -1
                then
                  let () = visited.(ni*c + nj) <- (d+1) in
                  Some (Continue (ni, nj))
                else None))
              |> sequence in
            Continue (d+1, next)
      else
        let grid = room.recursive in

        let visited = Array.make (4*r*c) (-1) in

        let pq = NodePQ.create () in
        let () = NodePQ.add pq (0, si, sj, sd) in

        loop () @@ fun () ->
          match NodePQ.pop_min pq with
          | None -> Stop None
          | Some (g, i, j, d) ->
            if (i, j, d) = (ti, tj, td) then
              Stop (Some g)
            else if visited.((i*c + j)*4 + d) <> -1 then
              Continue ()
            else
              let () =
                visited.((i*c + j)*4 + d) <- g;
                offsets |> List.iteri (fun od (oi, oj) ->
                  if od = d then (
                    let (ni, nj) = (i + oi, j + oj) in
                    if in_bounds ni nj r c then (
                      NodePQ.add pq (g + 1, ni, nj, opposite_dir d);
                    );
                  ) else (
                    match move_to_edge cache rooms grid.(i*c + j) (level-1) d od with
                    | None -> ()
                    | Some og ->
                      NodePQ.add pq (g + og, i, j, od)
                  );
                ) in
              Continue () in

    let () = Hashtbl.replace cache (name, level, sd, td) result in
    result


let () =
  let input = In_channel.with_open_text "input.txt" In_channel.input_all in
  let rooms = parse_rooms @@ String.split_all ~sep:"\n\n\n" input in
  let cache = Hashtbl.create 0 in
  move_to_edge cache rooms 'T' (8+1) dir_left dir_right
  |> Option.get
  |> Printf.printf "%d\n"
