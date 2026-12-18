let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let rec sum_map f l =
  match Seq.uncons l with
  | None -> 0
  | Some (hd, tl) -> f hd + sum_map f tl


let range a b =
  Seq.init (b-a) (fun i -> a + i)


let ds_make n = Array.make n (-1)


let rec ds_find ds i =
  if ds.(i) < 0 then
    i
  else
    let ri = ds_find ds ds.(i) in
    let () = ds.(i) <- ri in
    ri


let ds_join ds i j = (
  let ri = ds_find ds i in
  let rj = ds_find ds j in
  if ri <> rj then (
    if -ds.(ri) > -ds.(rj) then (
      ds.(ri) <- ds.(ri) + ds.(rj);
      ds.(rj) <- ri;
    ) else (
      ds.(rj) <- ds.(rj) + ds.(ri);
      ds.(ri) <- rj;
    );
  );
)


let ds_count ds i =
  let ri = ds_find ds i in
  -ds.(ri)


let offsets = [1, 0; 0, 1; -1, 0; 0, -1]


let get a i j r c =
  if 0 <= i && i < r && 0 <= j && j < c then
    a.(i*c + j)
  else ' '


let set a i j r c e = (
  if 0 <= i && i < r && 0 <= j && j < c then (
    a.(i*c + j) <- e;
  );
)


let print_map a r c = (
  for i = 0 to r-1 do
    for j = 0 to c-1 do
      Printf.printf "%c" a.(i*c + j);
    done;
    Printf.printf "\n";
  done;
)

let fix_trace_vertex a ds i j r c = (
  let edges =
    offsets |> List.to_seq |> sum_map (fun (oi, oj) ->
      let e = get a (i+oi) (j+oj) r c in
      if e = '|' || e = '-' then 1 else 0) in

  let walls =
    offsets |> List.to_seq |> sum_map (fun (oi, oj) ->
      let e = get a (i+oi) (j+oj) r c in
      if e = ' ' then 1 else 0) in

  if edges = 2 && walls < 2 then (
    offsets |> List.iter (fun (oi, oj) ->
      if get a (i+oi) (j+oj) r c = '?' then (
        set a (i+oi) (j+oj) r c ' ';
      ));
  ) else if walls = 2 && edges < 2 then (
    offsets |> List.iter (fun (oi, oj) ->
      let (ni, nj) = (i + oi, j + oj) in
      if get a ni nj r c = '?' then (
        set a ni nj r c (if oi = 0 then '-' else '|');
        if ni mod 2 = 0 then (
          ds_join ds (ni*c + (nj-1)) (ni*c + (nj+1));
        ) else (
          ds_join ds ((ni-1)*c + j) ((ni+1)*c + nj);
        );
      );
    );
  );
)


let fix_trace_edge a ds traces i j r c = (
  let (u, v) =
    if i mod 2 = 0 then
      (i*c + (j-1), i*c + (j+1))
    else
      ((i-1)*c + j, (i+1)*c + j) in
  if ds_find ds u = ds_find ds v && ds_count ds u < traces then (
    set a i j r c ' ';
  );
)


let fix_trace a ds traces i j r c = (
  if get a i j r c = '+' then (
    fix_trace_vertex a ds i j r c
  ) else if get a i j r c = '?' then (
    fix_trace_edge a ds traces i j r c
  );
)


let () =
  let input = In_channel.with_open_text "input.txt" read_input in

  let sr = List.length input in
  let sc = String.length (List.hd input) in
  let sa = String.concat "" input |> String.to_seq |> Array.of_seq in

  let r = 2*sr - 1 in
  let c = 2*sc - 1 in
  let a = Array.make (r*c) ' ' in

  for i = 0 to r-1 do
    for j = 0 to c-1 do
      if i mod 2 <> j mod 2 then (
        a.(i*c + j) <- '?';
      );
    done;
  done;

  for si = 0 to sr-1 do
    for sj = 0 to sc-1 do
      let (i, j) = (2*si, 2*sj) in
      let set_edges cu cr cd cl =
        set a (i-1) j r c cu;
        set a i (j+1) r c cr;
        set a (i+1) j r c cd;
        set a i (j-1) r c cl in
      let e = sa.(si*sc + sj) in
      if e = '#' then
        a.(i*c + j) <- ' '
      else
        a.(i*c + j) <- '+';
      match e with
      | '.' -> ()
      | '#' -> set_edges ' ' ' ' ' ' ' '
      | '|' -> set_edges '|' ' ' '|' ' '
      | '-' -> set_edges ' ' '-' ' ' '-'
      | 'F' -> set_edges ' ' '-' '|' ' '
      | '7' -> set_edges ' ' ' ' '|' '-'
      | 'L' -> set_edges '|' '-' ' ' ' '
      | 'J' -> set_edges '|' ' ' ' ' '-'
      | _ -> assert false
    done;
  done;
  
  let ds = ds_make (r*c) in
  for i = 0 to r-1 do
    for j = 0 to c-1 do
      if i mod 2 <> j mod 2 then
        let e = a.(i*c + j) in
        if e = '-' then (
          ds_join ds (i*c + (j-1)) (i*c + (j+1));
        ) else if e = '|' then (
          ds_join ds ((i+1)*c + j) ((i-1)*c + j);
        );
    done;
  done;

  let number_of_traces =
    range 0 sr |> sum_map (fun si ->
      range 0  sc |> sum_map (fun sj ->
        let (i, j) = (2*si, 2*sj) in
        if a.(i*c + j) = '+' then 1 else 0)) in

  let all_fixed () =
    range 0 r |> Seq.for_all (fun i ->
      range 0 c |> Seq.for_all (fun j ->
        a.(i*c + j) <> '?')) in

  while not (all_fixed ()) do
    for i = 0 to r-1 do
      for j = 0 to c-1 do
        fix_trace a ds number_of_traces i j r c;
      done;
    done;
  done;

  (* print_map a r c; *)

  for si = 0 to sr-1 do
    for sj = 0 to sc-1 do
      let (i, j) = (2*si, 2*sj) in
      if a.(i*c + j) = '+' then (
        let f oi oj =
          let (ni, nj) = (i+oi, j+oj) in
          let e = get a ni nj r c in
          e = '-' || e = '|' in
        let s =
          match (f (-1) 0, f 0 1, f 1 0, f 0 (-1)) with
          | (true, true, false, false) -> 'L'
          | (true, false, true, false) -> '|'
          | (true, false, false, true) -> 'J'
          | (false, true, true, false) -> 'F'
          | (false, true, false, true) -> '-'
          | (false, false, true, true) -> '7'
          | _ -> assert false in
        sa.(si*sc + sj) <- s
      ) else (
        sa.(si*sc + sj) <- '#';
      );
    done;
  done;

  range 0 sr |> sum_map (fun si ->
    range 0 sc |> sum_map (fun sj ->
      let t =
        match sa.(si*sc + sj) with
        | '|' -> 2
        | '-' -> 3
        | 'F' -> 5
        | '7' -> 7
        | 'L' -> 11
        | 'J' -> 13
        | _ -> 0 in
      t * (si + 1000*sj + 1)))
  |> Printf.printf "%d\n"
