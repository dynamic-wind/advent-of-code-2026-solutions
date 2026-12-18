type button =
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of int * int
  | Octal
  | Backspace


let (<|>) a b s =
  match a s with
  | Some _ as r -> r
  | None -> b s


let parse_button =
      (fun s -> Scanf.sscanf_opt s "[%d]" (fun n -> Append n))
  <|> (fun s -> Scanf.sscanf_opt s "[*%d]" (fun n -> Multiply n))
  <|> (fun s -> Scanf.sscanf_opt s "[/%d]" (fun n -> Divide n))
  <|> (fun s -> Scanf.sscanf_opt s "[%d->%d]" (fun n m -> Replace (n, m)))
  <|> (fun s -> if String.equal s "[oct]" then Some Octal else None)
  <|> (fun s -> if String.equal s "[bksp]" then Some Backspace else None)


type ('r, 'a) loop_case = Stop of 'r | Continue of 'a

let rec loop x f =
  match f x with
  | Stop r -> r
  | Continue y -> loop y f


let use_replace n a b =
  assert (0 <= a && a <= 9 && 0 <= b && b <= 9);
  let replace d = if d = a then b else d in
  if n = 0 then
    replace 0
  else
    loop (0, n, 1) @@ fun (r, k, p) ->
      if k = 0 then
        Stop r
      else
        let (q, d) = (k / 10, k mod 10) in
        Continue (r + (replace d)*p, q, 10*p)


let use_octal n =
  loop (0, n, 1) @@ fun (r, k, p) ->
    if k = 0 then
      Stop r
    else
      let (q, d) = (k / 8, k mod 8) in
      Continue (r + d*p, q, 10*p)


let use_button b n =
  let r = 
    match b with
    | Append d ->
      assert (0 <= d && d <= 9);
      10*n + d
    | Multiply d -> n * d
    | Divide d -> n / d
    | Replace (a, b) -> use_replace n a b
    | Octal -> use_octal n
    | Backspace -> n / 10 in
  if r < 10000 then r else n


let () =
  let line = In_channel.with_open_text "input.txt" input_line in
  let buttons =
    List.map (Fun.compose Option.get parse_button)
      (String.split_on_char ' ' line) in

  let visited = Hashtbl.create 0 in

  loop [0] (fun current ->
    if List.is_empty current then
      Stop ()
    else
      let next =
        current |> List.concat_map (fun n ->
          buttons |> List.filter_map (fun b ->
            let m = use_button b n in
            if Hashtbl.mem visited m then
              None
            else
              let () = Hashtbl.replace visited m () in
              Some m)) in
      Continue next);

  Hashtbl.to_seq_keys visited
  |> Seq.fold_left (+) 0
  |> Printf.printf "%d\n"
