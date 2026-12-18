let (/!) a b =
  let () = assert (a mod b = 0) in
  a / b


let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


type location_description =
| IsAt of int * int
| IsFrom of int * int * string
| IsBetween of string * string


let (<|>) a b s =
  match a s with
  | Some _ as r -> r
  | None -> b s


let parse_line =
      (fun line -> Scanf.sscanf_opt line "%s is at %d,%d" (fun s x y ->
        (s, IsAt (x, y))))
  <|> (fun line -> Scanf.sscanf_opt line "%s is %d,%d from %s" (fun s x y t ->
        (s, IsFrom (x, y, t))))
  <|> (fun line -> Scanf.sscanf_opt line "%s is between %s and %s" (fun s a b ->
        (s, IsBetween (a, b))))


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let parsed_input = List.map (Fun.compose Option.get parse_line) input in
  let location_descriptions = List.to_seq parsed_input |> Hashtbl.of_seq in

  let coords = Hashtbl.create 0 in

  let rec find_coord u =
    let cached = Hashtbl.find_opt coords u in
    match cached with
    | Some xy -> xy
    | None ->
      let xy = 
        match Hashtbl.find location_descriptions u with
        | IsAt (x, y) -> (x, y)
        | IsFrom (dx, dy, v) ->
          let (vx, vy) = find_coord v in
          (vx + dx, vy + dy)
        | IsBetween (v, w) ->
          let (vx, vy) = find_coord v in
          let (wx, wy) = find_coord w in
          ((vx + wx) /! 2, (vy + wy) /! 2) in
      let () = Hashtbl.replace coords u xy in
      xy in

  let (x, y) = find_coord "SHOVEL" in
  Printf.printf "%d,%d" x y
