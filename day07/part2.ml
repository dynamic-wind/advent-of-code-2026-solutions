let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


type location_description =
| IsAt of float * float
| IsFrom of string * float * float
| IsBetween of string * string


let (<|>) a b s =
  match a s with
  | Some _ as r -> r
  | None -> b s


let parse_line =
      (fun line -> Scanf.sscanf_opt line "%s is at %f,%f" (fun s x y ->
        (s, IsAt (x, y))))
  <|> (fun line -> Scanf.sscanf_opt line "%s is %f,%f from %s" (fun s x y t ->
        (s, IsFrom (t, x, y))))
  <|> (fun line -> Scanf.sscanf_opt line "%s is between %s and %s" (fun s a b ->
        (s, IsBetween (a, b))))


let swap array i j = (
  let t = array.(i) in
  array.(i) <- array.(j);
  array.(j) <- t;
)


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let location_descriptions =
    List.map (Fun.compose Option.get parse_line) input in

  let locations =
    location_descriptions |> List.concat_map (fun (u, d) ->
      match d with
      | IsAt (_, _) -> [u]
      | IsFrom (v, _, _) -> [u; v]
      | IsBetween (v, w) -> [u; v; w])
    |> List.sort_uniq String.compare in

  let location_ids = Hashtbl.create 0 in

  locations |> List.iteri (fun i u ->
    Hashtbl.replace location_ids u i);

  let m = 2 * (List.length location_descriptions) in
  let n = 2 * (List.length locations) in

  let a = Array.init (m*n) (Fun.const 0.0) in
  let b = Array.init m (Fun.const 0.0) in
  let x = Array.init n (Fun.const 0.0) in
  let p = Array.init n Fun.id in

  location_descriptions |> List.iteri (fun i (u, d) ->
    let uj = Hashtbl.find location_ids u in
    match d with
    | IsAt (ux, uy) ->
      a.((2*i)*n + (2*uj)) <- 1.0;
      b.(2*i) <- ux;
      a.((2*i+1)*n + (2*uj+1)) <- 1.0;
      b.(2*i+1) <- uy;
    | IsFrom (v, dx, dy) ->
      let vj = Hashtbl.find location_ids v in
      a.((2*i)*n + (2*uj)) <- 1.0;
      a.((2*i)*n + (2*vj)) <- -1.0;
      b.(2*i) <- dx;
      a.((2*i+1)*n + (2*uj+1)) <- 1.0;
      a.((2*i+1)*n + (2*vj+1)) <- -1.0;
      b.(2*i+1) <- dy;
    | IsBetween (v, w) ->
      let vj = Hashtbl.find location_ids v in
      let wj = Hashtbl.find location_ids w in
      a.((2*i)*n + (2*uj)) <- 2.0;
      a.((2*i)*n + (2*vj)) <- -1.0;
      a.((2*i)*n + (2*wj)) <- -1.0;
      a.((2*i+1)*n + (2*uj+1)) <- 2.0;
      a.((2*i+1)*n + (2*vj+1)) <- -1.0;
      a.((2*i+1)*n + (2*wj+1)) <- -1.0;
  );

  for k = 0 to m-1 do
    let rec choose_pivot i j ri rj s =
      if j >= n then (
        (ri, rj)
      ) else if i >= m then
        choose_pivot k (j+1) ri rj s
      else if Float.abs a.(i*n + j) > s then
        choose_pivot (i+1) j i j (Float.abs a.(i*n + j))
      else
        choose_pivot (i+1) j ri rj s in

    let pi, pj = choose_pivot (k+1) k (-1) (-1) 0.0 in
    assert (Float.abs a.(pi*n + pj) >= 1e-14);

    if pi <> k then (
      for j = 0 to n-1 do
        swap a (k*n + j) (pi*n + j);
      done;
      swap b k pi;
    );

    if pj <> k then (
      for i = 0 to m-1 do
        swap a (i*n + k) (i*n + pj);
      done;
      swap p k pj;
    );

    for i = k+1 to m-1 do
      let s = a.(i*n + k) /. a.(k*n + k) in
      for j = k to n-1 do
        a.(i*n + j) <- a.(i*n + j) -. s *. a.(k*n + j);
      done;
      b.(i) <- b.(i) -. s *. b.(k);
      assert (Float.abs a.(i*n + k) < 1e-14);
    done;
  done;

  for j = m to n-1 do
    x.(p.(j)) <- 0.0;
  done;

  for i = m-1 downto 0 do
    x.(p.(i)) <- b.(i);

    for j = i+1 to n-1 do
      x.(p.(i)) <- x.(p.(i)) -. a.(i*n + j) *. x.(p.(j));
    done;

    if Float.abs a.(i*n + i) < 1e-14 then (
      assert (Float.abs x.(p.(i)) < 1e-14);
    ) else (
      x.(p.(i)) <- x.(p.(i)) /. a.(i*n + i);
    );
  done;

  let x_id = Hashtbl.find location_ids "X" in
  let rx = Float.round x.(2*x_id) in
  let ry = Float.round x.(2*x_id+1) in
  Printf.printf "%d,%d\n" (int_of_float rx) (int_of_float ry);
