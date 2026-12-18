let rec map_sum f l =
  match Seq.uncons l with
  | None -> 0
  | Some (hd, tl) -> f hd + map_sum f tl


let range a b =
  Seq.init (b-a) (fun i -> a + i)


let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let offsets = [(1, 0); (0, 1); (-1, 0); (0, -1)]


let get a i j r c =
  if 0 <= i && i < r && 0 <= j && j < c then
    a.(i*c + j)
  else '#'


let rec fix_trace_at a i j r c = (
  if get a i j r c = '.' then (
    let f oi oj =
      match get a (i+oi) (j+oj) r c with
      | '.' -> 2
      | '#' -> 0
      | '|' -> if oj = 0 then 1 else 0
      | '-' -> if oi = 0 then 1 else 0
      | 'F' -> if oi = -1 || oj = -1 then 1 else 0
      | '7' -> if oi = -1 || oj =  1 then 1 else 0
      | 'L' -> if oi =  1 || oj = -1 then 1 else 0
      | 'J' -> if oi =  1 || oj =  1 then 1 else 0
      |  _  -> assert false in
    let t = 
      match (f (-1) 0, f 0 (-1), f 0 1, f 1 0) with
      | (1, 1, _, _) -> 'J'
      | (1, _, 1, _) -> 'L'
      | (1, _, _, 1) -> '|'
      | (_, 1, 1, _) -> '-'
      | (_, 1, _, 1) -> '7'
      | (_, _, 1, 1) -> 'F'
      | (0, 0, _, _) -> 'F'
      | (0, _, 0, _) -> '7'
      | (0, _, _, 0) -> '-'
      | (_, 0, 0, _) -> '|'
      | (_, 0, _, 0) -> 'L'
      | (_, _, 0, 0) -> 'J'
      | _ -> '.' in
    if t <> '.' then (
      a.(i*c + j) <- t;
      offsets |> List.iter (fun (oi, oj) ->
        fix_trace_at a (i+oi) (j+oj) r c;
      );
    );
  );
)


let () =
  let input = In_channel.with_open_text "input.txt" read_input in

  let r = List.length input in
  let c = String.length (List.hd input) in

  let a = String.concat "" input |> String.to_seq |> Array.of_seq in

  for i = 0 to r-1 do
    for j = 0 to c-1 do
      fix_trace_at a i j r c;
    done;
  done;

  range 0 r |> map_sum (fun i ->
    range 0 c |> map_sum (fun j ->
      let t =
        match a.(i*c + j) with
        | '|' -> 2
        | '-' -> 3
        | 'F' -> 5
        | '7' -> 7
        | 'L' -> 11
        | 'J' -> 13
        | _ -> 0 in
      t * (i + 1000*j + 1)))
  |> Printf.printf "%d\n"
