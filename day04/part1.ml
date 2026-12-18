let (let*) = Option.bind


let range a b =
  List.init (b-a) (fun k -> a + k)


let rec split_at n l =
  if n <= 0 then ([], l)
  else match l with
  | [] -> ([], [])
  | hd::tl ->
    let (chunk, rest) = split_at (n-1) tl in
    (hd::chunk, rest)


let rec chunks n l =
  let () = assert (n > 0) in
  let (chunk, rest) = split_at n l in
  if rest = []
    then [chunk]
    else chunk :: chunks n rest


let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


let rec unify a b =
  let char_unify x y =
    if x = '?' then Some y
    else if y = '?' then Some x
    else if x = y then Some x
    else None in

  match (a, b) with
  | (a, []) -> Some a
  | ([], b) -> Some b
  | (ha::ta, hb::tb) ->
    let* c = char_unify ha hb in
    let* t = unify ta tb in
    Some (c :: t)


let try_n_instructions n l =
  if n >= List.length l then
    true
  else
    let unify_accum a_opt b =
      let* a = a_opt in
      unify a b in
    let unify_id = Some (List.init n (Fun.const '?')) in
    let unified_opt = List.fold_left unify_accum unify_id (chunks n l) in
    Option.is_some unified_opt


let solve s =
  let l = String.to_seq s |> List.of_seq in
  range 1 ((String.length s) + 1) |> List.find (fun n ->
    try_n_instructions n l)


let () =
  let input = In_channel.with_open_text "input.txt" read_input in

  input
  |> List.map solve
  |> List.fold_left (+) 0
  |> Printf.printf "%d\n"
